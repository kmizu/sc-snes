package scsnes

/** A bus operation or an internal wait advances the handheld by one M-cycle. */
private[scsnes] trait GbBus:
  def cycle(): Unit
  def read(address: Int): Int
  def write(address: Int,value: Int): Unit
  def pending: Int
  def acknowledge(mask: Int): Unit

private[scsnes] final class Sm83(bus: GbBus):
  // Indexed by the 3-bit operand code, with 6 reserved for (HL).
  val r = Array(0,0x14,0,0,0xc0,0x60,0,1)
  var pc = 0x100
  var sp = 0xfffe
  var f = 0
  var ime, halted, stopped, locked = false
  private var enable, repeatFetch = false
  private inline val Z = 128
  private inline val N = 64
  private inline val H = 32
  private inline val C = 16
  private def zero(v: Int) = if (v & 255) == 0 then Z else 0
  private def carry = (f >> 4) & 1
  private def read(address: Int): Int =
    bus.cycle()
    bus.read(address & 65535)
  private def write(address: Int,v: Int): Unit =
    bus.cycle()
    bus.write(address & 65535,v & 255)
  private def byte(): Int =
    val v = read(pc)
    pc = (pc+1) & 65535
    v
  private def word() = byte() | byte() << 8
  private def pair(i: Int) = if i == 3 then sp else r(i*2) << 8 | r(i*2+1)
  private def setPair(i: Int,v: Int): Unit =
    if i == 3 then sp = v & 65535
    else
      r(i*2) = v >> 8 & 255
      r(i*2+1) = v & 255
  private def operand(i: Int) = if i == 6 then read(pair(2)) else r(i)
  private def store(i: Int,v: Int): Unit =
    if i == 6 then write(pair(2),v) else r(i) = v & 255
  private def push(v: Int): Unit =
    bus.cycle()
    sp = (sp-1) & 65535
    write(sp,v >> 8)
    sp = (sp-1) & 65535
    write(sp,v)
  private def pop(): Int =
    val v = read(sp) | read(sp+1) << 8
    sp = (sp+2) & 65535
    v
  private def condition(i: Int): Boolean =
    ((f & (if i < 2 then Z else C)) != 0) == ((i & 1) != 0)

  private def alu(op: Int,v: Int): Unit =
    val a = r(7)
    val extra = if op == 1 || op == 3 then carry else 0
    val t = op match
      case 0 | 1 => a+v+extra
      case 2 | 3 | 7 => a-v-extra
      case 4 => a & v
      case 5 => a ^ v
      case _ => a | v
    f = zero(t)
    if op < 4 || op == 7 then
      if op >= 2 then f |= N
      if ((a ^ v ^ t) & 16) != 0 then f |= H
      if (t & 256) != 0 then f |= C
    else if op == 4 then f |= H
    if op != 7 then r(7) = t & 255

  private def rotate(op: Int,v: Int): Int =
    val b = op match
      case 0 | 2 | 4 => v >> 7
      case 6 => 0
      case _ => v & 1
    val t = (op match
      case 0 => v << 1 | b
      case 1 => v >> 1 | b << 7
      case 2 => v << 1 | carry
      case 3 => v >> 1 | carry << 7
      case 4 => v << 1
      case 5 => v >> 1 | (v & 128)
      case 6 => v >> 4 | v << 4
      case _ => v >> 1) & 255
    f = zero(t) | b << 4
    t

  private def decimal(): Unit =
    val subtract = (f & N) != 0
    var t = r(7)
    val hi = (f & C) != 0 || (!subtract && t > 0x99)
    val lo = (f & H) != 0 || (!subtract && (t & 15) > 9)
    val fix = (if hi then 0x60 else 0) + (if lo then 6 else 0)
    t += (if subtract then -fix else fix)
    r(7) = t & 255
    f = (f & N) | zero(t) | (if hi then C else 0)

  private def prefix(op: Int): Unit =
    val i = op & 7
    val bit = (op >> 3) & 7
    val mask = 1 << bit
    val v = operand(i)
    (op >> 6) match
      case 0 => store(i,rotate(bit,v))
      case 1 => f = (f & C) | H | zero(v & mask)
      case 2 => store(i,v & ~mask)
      case _ => store(i,v | mask)

  private def ret(): Unit =
    pc = pop()
    bus.cycle()

  private def execute(op: Int): Unit =
    val y = op >> 3 & 7
    val z = op & 7
    val p = y >> 1
    val odd = (y & 1) != 0
    (op >> 6) match
      case 0 => z match
        case 0 =>
          if y == 1 then
            val dest = word()
            write(dest,sp)
            write(dest+1,sp >> 8)
          else if y == 2 then
            stopped = true
          else if y >= 3 then
            val d = byte().toByte
            if y == 3 || condition(y-4) then
              bus.cycle()
              pc = (pc+d) & 65535
        case 1 =>
          if !odd then setPair(p,word())
          else
            val a = pair(2)
            val b = pair(p)
            bus.cycle()
            f = (f & Z) | (if ((a & 4095)+(b & 4095)) > 4095 then H else 0) |
              (if a+b > 65535 then C else 0)
            setPair(2,a+b)
        case 2 =>
          val address = pair(p.min(2))
          if odd then r(7) = read(address) else write(address,r(7))
          if p >= 2 then setPair(2,address+(if p == 2 then 1 else -1))
        case 3 =>
          bus.cycle()
          setPair(p,pair(p)+(if odd then -1 else 1))
        case 4 | 5 =>
          val v = operand(y)
          val t = v+(if z == 4 then 1 else -1)
          f = (f & C) | zero(t) | (if z == 5 then N else 0) | (if ((v ^ t) & 16) != 0 then H else 0)
          store(y,t)
        case 6 => store(y,byte())
        case _ => y match
          case 0 | 1 | 2 | 3 =>
            r(7) = rotate(y,r(7))
            f &= C
          case 4 => decimal()
          case 5 => r(7) ^= 255; f |= N | H
          case 6 => f = (f & Z) | C
          case _ => f = (f & (Z | C)) ^ C
      case 1 =>
        if op != 0x76 then store(y,operand(z))
        else if !ime && bus.pending != 0 then repeatFetch = true
        else halted = true
      case 2 => alu(y,operand(z))
      case _ => z match
        case 0 =>
          if y < 4 then
            bus.cycle()
            if condition(y) then ret()
          else if !odd then
            val a = 0xff00 | byte()
            if y == 4 then write(a,r(7)) else r(7) = read(a)
          else
            val d = byte()
            val t = sp + d.toByte
            f = (if (sp & 255)+d > 255 then C else 0) | (if (sp & 15)+(d & 15) > 15 then H else 0)
            bus.cycle()
            if y == 5 then
              bus.cycle()
              sp = t & 65535
            else setPair(2,t)
        case 1 =>
          if !odd then
            val v = pop()
            if p == 3 then
              r(7) = v >> 8
              f = v & 0xf0
            else setPair(p,v)
          else p match
            case 0 => ret()
            case 1 => ret(); ime = true
            case 2 => pc = pair(2)
            case _ => bus.cycle(); sp = pair(2)
        case 2 =>
          if y < 4 then
            val a = word()
            if condition(y) then
              bus.cycle()
              pc = a
          else
            val a = if odd then word() else 0xff00 | r(1)
            if p == 2 then write(a,r(7)) else r(7) = read(a)
        case 3 => y match
          case 0 => pc = word(); bus.cycle()
          case 1 => prefix(byte())
          case 6 => ime = false; enable = false
          case 7 => enable = true
          case _ => locked = true
        case 4 | 5 =>
          if z == 5 && !odd then push(if p == 3 then r(7) << 8 | f else pair(p))
          else if (z == 4 && y < 4) || op == 0xcd then
            val a = word()
            if op == 0xcd || condition(y) then
              push(pc)
              pc = a
          else locked = true
        case 6 => alu(y,byte())
        case _ => push(pc); pc = y << 3

  // While STOP holds the core the address points to the padding byte.
  // Skip that byte on the way back to the instruction stream.
  def wake(): Unit =
    if stopped then
      stopped = false
      pc = (pc+1) & 65535

  def step(): Unit =
    val request = bus.pending
    if locked || (stopped || halted) && request == 0 then
      bus.cycle()
      return
    halted = false
    wake()
    if ime && request != 0 then
      ime = false
      enable = false
      repeatFetch = false
      bus.cycle()
      bus.cycle()
      // An upper-byte write to IE can change the selected interrupt.
      // A lower-byte write to IE comes too late to redirect this dispatch.
      sp = (sp-1) & 65535
      write(sp,pc >> 8)
      val bit = Integer.lowestOneBit(bus.pending)
      sp = (sp-1) & 65535
      write(sp,pc)
      bus.acknowledge(bit)
      bus.cycle()
      pc = if bit == 0 then 0 else 0x40 + Integer.numberOfTrailingZeros(bit)*8
    else
      val op = read(pc)
      if !repeatFetch then pc = (pc+1) & 65535
      repeatFetch = false
      if enable then
        ime = true
        enable = false
      execute(op)
