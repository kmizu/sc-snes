package scsnes

trait Bus:
  def read(addr: Int): Int
  def write(addr: Int, value: Int): Unit
  def idle(): Unit = ()

/** Ricoh 5A22 CPU. PBR and DBR are stored already shifted into bits 16..23. */
final class Cpu(bus: Bus):
  private final val N = 128
  private final val V = 64
  private final val M = 32
  private final val X = 16
  private final val D = 8
  private final val I = 4
  private final val Z = 2
  private final val C = 1
  var a, x, y, dp, db, pb, pc = 0
  var s = 0x1ff
  var p = 0x34
  var emulation = true
  var waiting, stopped, nmi, irq = false
  // A sampled IRQ survives a change to I in the instruction's final cycle.
  private[scsnes] var sampledIrq = false
  private[scsnes] var opcode = -1
  private var cycles = 0

  def reset(): Unit =
    a = 0; x = 0; y = 0; dp = 0; db = 0; pb = 0
    emulation = true; p = 0x34; s = 0x1ff
    waiting = false; stopped = false; nmi = false; irq = false
    sampledIrq = false
    prefetched = -1
    pc = word(0xfffc)

  private inline def has(f: Int) = (p & f) != 0
  private inline def flag(f: Int, b: Boolean): Unit = p = if b then p | f else p & ~f
  private def status(value: Int): Unit =
    p = if emulation then value | M | X else value
    if has(X) then
      x &= 255
      y &= 255
  private def nz(value: Int, mask: Int): Int =
    val v = value & mask
    flag(N, v > (mask >> 1))
    flag(Z, v == 0)
    v
  private inline def rd(addr: Int) = bus.read(addr & 0xffffff)
  private inline def wr(addr: Int, v: Int): Unit = bus.write(addr & 0xffffff, v & 255)
  private def word(addr: Int) = rd(addr) | (rd(addr+1) << 8)
  private def bankWord(addr: Int) = rd(addr) | (rd((addr & 0xff0000) | ((addr+1) & 65535)) << 8)
  private def next(): Int =
    val b = rd(pb | pc)
    pc = (pc + 1) & 65535
    b
  private def imm(mask: Int): Int = if mask == 255 then next() else next() | (next() << 8)
  private def abs() = imm(65535)
  private def longAddr() = abs() | (next() << 16)
  // Direct page and stack-relative data stay in bank zero. Indirect
  // operands use their resolved bank and may carry into the next one.
  private def highData(addr: Int): Int =
    val mode = opcode & 31
    if mode == 3 || (mode & 15) >= 4 && (mode & 15) <= 6 then (addr+1) & 65535
    else addr+1
  private def load(addr: Int, mask: Int) =
    if mask == 255 then rd(addr) else rd(addr) | (rd(highData(addr)) << 8)
  private def store(addr: Int, v: Int, mask: Int): Unit =
    wr(addr, v)
    if mask == 65535 then wr(highData(addr), v >> 8)
  // Unlike a normal store, the low byte commits last on a memory ALU cycle.
  private def writeModified(at: Int,v: Int,mask: Int): Unit =
    bus.idle()
    if mask == 65535 then
      cycles += 2
      wr(highData(at),v >> 8)
    wr(at,v)
  private def stack(v: Int): Int = if emulation then 0x100 | (v & 255) else v & 65535
  private def push(v: Int): Unit =
    wr(s,v)
    s = stack(s-1)
  private def pop(): Int =
    s = stack(s+1)
    rd(s)
  private def pushW(v: Int): Unit =
    push(v >> 8)
    push(v)
  private def popW() = pop() | (pop() << 8)
  // Instructions added with the 65816 use 16-bit stack addresses, restoring
  // the emulation-mode page only after the final bus access.
  private def push16(v: Int): Unit =
    wr(s,v >> 8)
    wr((s-1) & 65535,v)
    s = stack(s-2)
  private def interrupt(vector: Int, software: Boolean): Unit =
    if !emulation then push(pb >> 16)
    pushW(pc)
    push(if emulation && !software then p & ~X else p)
    pb = 0
    p = (p | I) & ~D
    pc = word(vector)

  private def direct(index: Int = -1): Int =
    val offset = next() + index.max(0)
    if (dp & 255) != 0 then
      cycles += 1
      bus.idle()
    if index >= 0 then bus.idle()
    if emulation && (dp & 255) == 0 then dp | (offset & 255)
    else (dp + offset) & 65535
  private def pointer(d: Int): Int =
    if emulation && (dp & 255) == 0 then rd(d) | (rd((d & 0xff00) | ((d+1) & 255)) << 8)
    else bankWord(d)
  private def indirectLong(): Int =
    val d = direct()
    bankWord(d) | (rd((d+2) & 65535) << 16)
  private def indexed(base: Int, index: Int, writing: Boolean): Int =
    if writing then bus.idle()
    else if !has(X) || (base & 255) + index > 255 then
      cycles += 1
      bus.idle()
    base + index
  private def address(mode: Int, writing: Boolean): Int = mode match
    case 1  =>
      val d = direct(x)
      // (dp,X) wraps the high pointer byte within the page even for unaligned D in E mode.
      if emulation then db | rd(d) | (rd((d & 0xff00) | ((d+1) & 255)) << 8)
      else db | bankWord(d)
    case 3 | 19 =>
      val at = (s + next()) & 65535
      bus.idle()
      if mode == 3 then at
      else
        val ptr = bankWord(at)
        bus.idle()
        (db | ptr) + y
    case 5  => direct()
    case 7  => indirectLong()
    case 13 => db | abs()
    case 15 => longAddr()
    case 17 => indexed(db | pointer(direct()), y, writing)
    case 18 => db | pointer(direct())
    case 21 => direct(x)
    case 23 => indirectLong() + y
    case 25 => indexed(db | abs(), y, writing)
    case 29 => indexed(db | abs(), x, writing)
    case 31 => longAddr() + x

  private def compare(v: Int, operand: Int, mask: Int): Unit =
    flag(C, v >= operand)
    nz(v - operand, mask)

  private def add(left: Int, right: Int, mask: Int, sub: Boolean): Int =
    val rhs = if sub then right ^ mask else right
    val sign = (mask + 1) >> 1
    var sum = left + rhs + (p & C)
    if has(D) then
      var shift = 0
      var carry = p & C
      sum = 0
      while (1 << shift) <= mask do
        var n = ((left >> shift) & 15) + ((rhs >> shift) & 15) + carry
        if (16 << shift) > mask then flag(V, (~(left ^ rhs) & (left ^ (n << shift)) & sign) != 0)
        if sub && n < 16 then n -= 6
        if !sub && n > 9 then n += 6
        carry = if n > 15 then 1 else 0
        sum |= (n & 15) << shift
        shift += 4
      flag(C, carry != 0)
    else
      flag(V, (~(left ^ rhs) & (left ^ sum) & sign) != 0)
      flag(C, sum > mask)
    sum
  private def branch(take: Boolean): Unit =
    val rel = next().toByte.toInt
    if take then
      cycles += 1
      if emulation && ((pc ^ (pc+rel)) & 0x100) != 0 then cycles += 1
      pc = (pc + rel) & 65535

  private def modify(kind: Int, v: Int, mask: Int): Int =
    val carry = p & C
    val res = kind match
      case 0 | 1 =>
        flag(C, v > mask/2)
        (v << 1) | (kind & carry)
      case 2 | 3 =>
        flag(C, (v & 1) != 0)
        (v >> 1) | ((kind & carry) * ((mask+1) >> 1))
      case 6 => v - 1
      case 7 => v + 1
    nz(res, mask)

  // Base bus cycles in 8-bit mode, excluding conditional and width penalties.
  private val timing = Array(
    7,6,7,4,5,3,5,6,3,2,2,4,6,4,6,5, 2,5,5,7,5,4,6,6,2,4,2,2,6,4,7,5,
    6,6,8,4,3,3,5,6,4,2,2,5,4,4,6,5, 2,5,5,7,4,4,6,6,2,4,2,2,4,4,7,5,
    6,6,2,4,7,3,5,6,3,2,2,3,3,4,6,5, 2,5,5,7,7,4,6,6,2,4,3,2,4,4,7,5,
    6,6,6,4,3,3,5,6,4,2,2,6,5,4,6,5, 2,5,5,7,4,4,6,6,2,4,4,2,6,4,7,5,
    2,6,4,4,3,3,3,6,2,2,2,3,4,4,4,5, 2,6,5,7,4,4,4,6,2,5,2,2,4,5,5,5,
    2,6,2,4,3,3,3,6,2,2,2,4,4,4,4,5, 2,5,5,7,4,4,4,6,2,4,2,2,4,4,4,5,
    2,6,3,4,3,3,5,6,2,2,2,3,4,4,6,5, 2,5,5,7,6,4,6,6,2,4,3,3,6,4,7,5,
    2,6,3,4,3,3,5,6,2,2,2,3,4,4,6,5, 2,5,5,7,5,4,6,6,2,4,4,2,8,4,7,5)

  // MDMA takes over after the next fetch. Retain its result even when
  // the transfer outlives the field in which it was requested.
  private var prefetched = -1
  private[scsnes] def prefetch(): Unit = prefetched = rd(pb | pc)
  private def fetchOpcode(): Int =
    if prefetched < 0 then next()
    else
      val value = prefetched
      prefetched = -1
      pc = (pc+1) & 65535
      value

  def step(): Int =
    val paid = if prefetched < 0 then 0 else 1
    execute() - paid

  private def execute(): Int =
    opcode = -1
    if stopped then return 2
    if nmi || irq || sampledIrq then
      waiting = false
      if nmi || sampledIrq || !has(I) then
        sampledIrq = false
        // The aborted opcode fetch is observable on read-sensitive ports.
        if prefetched < 0 then rd(pb | pc) else prefetched = -1
        bus.idle()
        interrupt(if nmi then (if emulation then 0xfffa else 0xffea) else (if emulation then 0xfffe else 0xffee), false)
        nmi = false
        return if emulation then 7 else 8
    if waiting then return 2
    val op = fetchOpcode()
    opcode = op
    val m = if has(M) then 255 else 65535
    val i = if has(X) then 255 else 65535
    val av = a & m
    val group = op >> 5
    val mode = op & 31
    cycles = timing(op)
    // Stack internal cycles precede the accesses that HDMA may interrupt.
    op match
      case 0x08 | 0x0b | 0x48 | 0x4b | 0x5a | 0x8b | 0xda => bus.idle()
      case 0x28 | 0x2b | 0x40 | 0x60 | 0x68 | 0x6b | 0x7a | 0xab | 0xfa =>
        bus.idle()
        bus.idle()
      case _ => ()
    def setA(v: Int): Unit = a = (a & ~m) | nz(v,m)
    def wide(mask: Int): Unit = if mask == 65535 then cycles += 1

    if ((mode & 1) == 1 || mode == 18) && (mode & 15) != 11 && op != 0x89 then
      wide(m)
      val at = if mode == 9 then 0 else address(mode, group == 4)
      if group == 4 then store(at,av,m)
      else
        val v = if mode == 9 then imm(m) else load(at,m)
        group match
          case 0 => setA(av | v)
          case 1 => setA(av & v)
          case 2 => setA(av ^ v)
          case 3 => setA(add(av,v,m,false))
          case 5 => setA(v)
          case 6 => compare(av,v,m)
          case 7 => setA(add(av,v,m,true))
    else if (op & 31) == 16 then
      val f = (op >> 6) match
        case 0 => N
        case 1 => V
        case 2 => C
        case 3 => Z
      branch(has(f) == ((op & 32) != 0))
    else if (op & 7) == 6 && group != 4 && group != 5 then
      val at = address(mode-1,true)
      val v = modify(group,load(at,m),m)
      writeModified(at,v,m)
    else op match
      case 0x00 | 0x02 =>
        next()
        if !emulation then cycles += 1
        interrupt(if op == 0 then (if emulation then 0xfffe else 0xffe6) else (if emulation then 0xfff4 else 0xffe4),true)
      case 0x04 | 0x0c | 0x14 | 0x1c =>
        val at = address((mode & 15)+1,true)
        val v = load(at,m)
        flag(Z,(av & v) == 0)
        writeModified(at,if mode < 16 then v | av else v & ~av,m)
      case 0x24 | 0x2c | 0x34 | 0x3c | 0x89 =>
        wide(m)
        val v = if op == 0x89 then imm(m) else load(address(mode+1,false),m)
        if op != 0x89 then
          flag(N, v > m/2)
          flag(V, (v & ((m+1) >> 2)) != 0)
        flag(Z,(v & av) == 0)
      case 0x0a | 0x2a | 0x4a | 0x6a => setA(modify(group,av,m))
      case 0x1a => setA(av+1)
      case 0x3a => setA(av-1)
      case 0x18 => p &= ~C
      case 0x38 => p |= C
      case 0x58 => p &= ~I
      case 0x78 => p |= I
      case 0xb8 => p &= ~V
      case 0xd8 => p &= ~D
      case 0xf8 => p |= D
      case 0xc2 => status(p & ~next())
      case 0xe2 => status(p | next())
      case 0xfb =>
        val old = emulation
        emulation = has(C)
        flag(C,old)
        status(p)
        s = stack(s)
      case 0xeb =>
        a = (a >> 8) | ((a & 255) << 8)
        nz(a,255)
      case 0x08 => push(p)
      case 0x28 => status(pop())
      case 0x0b => push16(dp)
      case 0x2b => dp = nz(bankWord((s+1) & 65535),65535); s = stack(s+2)
      case 0x48 => wide(m); if m == 255 then push(a) else pushW(a)
      case 0x68 => wide(m); setA(if m == 255 then pop() else popW())
      case 0x5a | 0xda =>
        wide(i)
        val v = if op == 0xda then x else y
        if i == 255 then push(v) else pushW(v)
      case 0x7a | 0xfa =>
        wide(i)
        val v = nz(if i == 255 then pop() else popW(),i)
        if op == 0xfa then x = v else y = v
      case 0x4b => push(pb >> 16)
      case 0x8b => push(db >> 16)
      case 0xab => db = nz(rd((s+1) & 65535),255) << 16; s = stack(s+1)
      case 0xd4 => push16(bankWord(direct()))
      case 0xf4 => push16(abs())
      case 0x62 =>
        val rel = abs()
        bus.idle()
        push16(pc + rel)
      case 0x1b => s = stack(a)
      case 0x3b => a = nz(s,65535)
      case 0x5b => dp = nz(a,65535)
      case 0x7b => a = nz(dp,65535)
      case 0x8a => setA(x)
      case 0x98 => setA(y)
      case 0x9a => s = stack(x)
      case 0xba => x = nz(s,i)
      case 0xaa => x = nz(a,i)
      case 0xa8 => y = nz(a,i)
      case 0x9b => y = nz(x,i)
      case 0xbb => x = nz(y,i)
      case 0x88 => y = nz(y-1,i)
      case 0xc8 => y = nz(y+1,i)
      case 0xca => x = nz(x-1,i)
      case 0xe8 => x = nz(x+1,i)
      case 0x64 | 0x74 | 0x9c | 0x9e =>
        wide(m)
        store(address(if op == 0x9e then 29 else if op == 0x9c then 13 else mode+1,true),0,m)
      case 0x84 | 0x86 | 0x8c | 0x8e | 0x94 | 0x96 =>
        wide(i)
        val at = if mode >= 16 then direct(if op == 0x96 then y else x)
                 else if mode >= 12 then db | abs() else direct()
        store(at,if (op & 2) != 0 then x else y,i)
      case 0xa0 | 0xa2 | 0xa4 | 0xa6 | 0xac | 0xae | 0xb4 | 0xb6 | 0xbc | 0xbe |
           0xc0 | 0xc4 | 0xcc | 0xe0 | 0xe4 | 0xec =>
        wide(i)
        val idx = if (op & 2) == 0 then x else y
        val v = if mode < 4 then imm(i) else
          val at = (mode & 28) match
            case 4 => direct()
            case 12 => db | abs()
            case 20 => direct(idx)
            case 28 => indexed(db | abs(),idx,false)
          load(at,i)
        if group == 6 then compare(y,v,i)
        else if group == 7 then compare(x,v,i)
        else if (op & 2) != 0 then x = nz(v,i) else y = nz(v,i)
      case 0x20 =>
        val dest = abs()
        bus.idle()
        pushW(pc-1)
        pc = dest
      case 0x22 =>
        val dest = abs()
        // The bank byte can alias the first stack write.
        wr(s,pb >> 16)
        s = (s-1) & 65535
        bus.idle()
        val bank = next()
        push16(pc-1)
        pb = bank << 16
        pc = dest
      case 0x40 =>
        status(pop())
        pc = popW()
        if !emulation then
          pb = pop() << 16
          cycles += 1
      case 0x60 =>
        val saved = popW()
        bus.idle()
        pc = (saved+1) & 65535
      case 0x6b =>
        pc = (bankWord((s+1) & 65535)+1) & 65535
        pb = rd((s+3) & 65535) << 16
        s = stack(s+3)
      case 0x4c => pc = abs()
      case 0x5c =>
        val addr = longAddr()
        pc = addr & 65535
        pb = addr & 0xff0000
      case 0x6c => pc = bankWord(abs())
      case 0x7c | 0xfc =>
        val low = next()
        if op == 0xfc then push16(pc)
        val base = low | (next() << 8)
        bus.idle()
        pc = bankWord(pb | ((base+x) & 65535))
      case 0xdc =>
        val at = abs()
        pc = bankWord(at)
        pb = rd((at+2) & 65535) << 16
      case 0x80 => branch(true)
      case 0x82 =>
        val rel = abs()
        pc = (pc + rel) & 65535
      case 0x44 | 0x54 =>
        db = next() << 16
        val src = next() << 16
        wr(db | y,rd(src | x))
        val delta = if op == 0x54 then 1 else -1
        x = (x+delta) & i
        y = (y+delta) & i
        a = (a-1) & 65535
        if a != 65535 then pc = (pc-3) & 65535
      case 0x42 =>
        // WDM skips the signature byte without a valid bus access.
        pc = (pc+1) & 65535
        bus.idle()
      case 0xcb => waiting = true
      case 0xdb => stopped = true
      case 0xea => ()
    cycles
