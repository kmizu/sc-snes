package scsnes

/** ARM-state interpreter for the ST018. ARMv3 with 32-bit exception handling.
  * PC is kept at the next fetch address outside step, not at the value read
  * by a running instruction (+8, or +12 in the extra shifter cycle).
  */
private[scsnes] abstract class ArmV3:
  protected def load(address: Int,byte: Boolean): Int
  protected def store(address: Int,data: Int,byte: Boolean): Unit
  private val regs = new Array[Int](16)
  private val banks = Array.ofDim[Int](6,7)
  private val saved = new Array[Int](6)
  private var bank = 3
  private var psr = 0xd3
  private var pc8, shiftCarry, cost = 0
  private var decode, fetched = 0
  private var refill = true
  protected def fetchBus: Int = fetched
  private[scsnes] var irqLine, fiqLine = false
  private val N = 0x80000000
  private val Z = 0x40000000
  private val C = 0x20000000
  private val V = 0x10000000

  private[scsnes] def register(i: Int): Int = regs(i)
  private[scsnes] def statusWord: Int = psr
  protected def resetCore(): Unit =
    java.util.Arrays.fill(regs,0)
    java.util.Arrays.fill(saved,0)
    banks.foreach(a => java.util.Arrays.fill(a,0))
    bank = 3
    psr = 0xd3
    refill = true
    fetched = 0
    irqLine = false
    fiqLine = false

  private def modeIndex(m: Int): Int = (m & 31) match
    case 0 | 0x10 => 0
    case 1 | 0x11 => 1
    case 2 | 0x12 => 2
    case 3 | 0x13 => 3
    case 0x17 => 4
    case 0x1b => 5
    case _ => -1

  private def setPsr(value: Int): Unit =
    val next = modeIndex(value)
    if next >= 0 && next != bank then
      if bank == 1 || next == 1 then
        Array.copy(regs,8,banks(if bank == 1 then 1 else 0),0,5)
        Array.copy(banks(if next == 1 then 1 else 0),0,regs,8,5)
      Array.copy(regs,13,banks(bank),5,2)
      Array.copy(banks(next),5,regs,13,2)
      bank = next
    psr = if next >= 0 then value else (value & ~31) | (psr & 31)

  // ARMv3 PROG32: 26-bit modes share the low four register banks with
  // their 32-bit counterparts. Rn is an address, Rm includes NZCVIF and mode.
  private def legacy = (psr & 16) == 0
  private def pcPart(value: Int): Int = value & (if legacy then 0x03fffffc else ~3)
  private def packedPc(value: Int): Int =
    if legacy then pcPart(value) | (psr & 0xf0000003) | ((psr & 0xc0) << 20)
    else value
  private def restorePacked(value: Int): Unit =
    val control = if bank == 0 then psr & 0xc3 else (value & 3) | ((value >>> 20) & 0xc0)
    setPsr((value & 0xf0000000) | control)
  private def vectorAbort(address: Int): Boolean =
    if legacy && (address >>> 5) == 0 then
      exception(0x17,16)
      regs(14) = pc8
      true
    else false

  private def branch(to: Int): Unit =
    refill = true
    regs(15) = pcPart(to)
    cost += 2
  private def exception(mode: Int,vector: Int): Unit =
    val old = psr
    setPsr((psr & ~31) | mode | 0x80)
    saved(bank) = old
    regs(14) = (pc8-4) & (if (old & 16) == 0 then 0x03fffffc else ~3)
    branch(vector)
  private def reg(i: Int): Int = if i == 15 then pc8 else regs(i)
  private def put(i: Int,v: Int): Unit =
    if i == 15 then branch(v) else regs(i) = v
  private def carry = (psr >>> 29)&1
  private def nz(value: Int): Unit =
    psr = (psr & ~(N|Z)) | (value & N) | (if value == 0 then Z else 0)

  private def passes(cond: Int): Boolean =
    val yes = (cond >> 1) match
      case 0 => (psr & Z) != 0
      case 1 => (psr & C) != 0
      case 2 => psr < 0
      case 3 => (psr & V) != 0
      case 4 => (psr & (C|Z)) == C
      case 5 => ((psr ^ (psr << 3)) & N) == 0
      case 6 => ((psr ^ (psr << 3)) & N) == 0 && (psr & Z) == 0
      case _ => true
    yes != ((cond & 1) != 0)

  private def shifter(op: Int): Int =
    shiftCarry = psr & C
    if (op & 0x2000000) != 0 then
      val rot = (op >> 7)&30
      val out = Integer.rotateRight(op & 255,rot)
      if rot != 0 then shiftCarry = (out >>> 31) << 29
      return out
    val rs = (op & 16) != 0
    val rm = op & 15
    val x = if rm == 15 then packedPc(if rs then pc8+4 else pc8) else reg(rm)
    val kind = (op >> 5)&3
    var n = (op >> 7)&31
    if rs then
      cost += 1
      n = reg((op >> 8)&15)&255
      if n == 0 then return x
    else if n == 0 then
      if kind == 0 then return x
      if kind == 3 then
        shiftCarry = (x & 1) << 29
        return (carry << 31) | (x >>> 1)
      n = 32
    kind match
      case 0 =>
        shiftCarry = if n > 32 then 0 else ((x >>> (32-n))&1)<<29
        if n >= 32 then 0 else x << n
      case 1 =>
        shiftCarry = if n > 32 then 0 else ((x >>> (n-1))&1)<<29
        if n >= 32 then 0 else x >>> n
      case 2 =>
        shiftCarry = ((x >>> (n-1).min(31))&1)<<29
        x >> n.min(31)
      case _ =>
        val out = Integer.rotateRight(x,n)
        shiftCarry = (out >>> 31)<<29
        out

  private def alu(op: Int,rn: Int,rd: Int): Unit =
    val code = (op >> 21)&15
    val test = code >= 8 && code < 12
    val set = (op & 0x100000) != 0
    if test && !set then
      val spsr = (op & 0x400000) != 0
      if (code & 1) == 0 then put(rd,if spsr && bank != 0 then saved(bank) else psr)
      else
        val value = shifter(op)
        val mask = (if (op & 0x80000) != 0 then 0xf0000000 else 0) |
          (if (op & 0x10000) != 0 && bank != 0 then 0xdf else 0)
        if spsr && bank != 0 then saved(bank) = (saved(bank) & ~mask) | (value & mask)
        else setPsr((psr & ~mask) | (value & mask))
      return
    val a = if rn == 15 && (op & 0x2000010) == 16 then pcPart(pc8+4) else reg(rn)
    val b = shifter(op)
    val packedWrite = legacy && set && rd == 15
    val flags = set && !packedWrite && (rd != 15 || test)
    def add(x: Int,y: Int,c: Int): Int =
      val sum = (x & 0xffffffffL) + (y & 0xffffffffL) + c
      val out = sum.toInt
      if flags then
        shiftCarry = if sum > 0xffffffffL then C else 0
        psr = (psr & ~V) | (((x ^ out) & (y ^ out) & N) >>> 3)
      out
    val result = code match
      case 0 | 8 => a & b
      case 1 | 9 => a ^ b
      case 2 | 10 => add(a,~b,1)
      case 3 => add(b,~a,1)
      case 4 | 11 => add(a,b,0)
      case 5 => add(a,b,carry)
      case 6 => add(a,~b,carry)
      case 7 => add(b,~a,carry)
      case 12 => a | b
      case 13 => b
      case 14 => a & ~b
      case 15 => ~b
    if flags then
      nz(result)
      psr = (psr & ~C) | shiftCarry
    if packedWrite then restorePacked(result)
    if !test then
      if !packedWrite && rd == 15 && set && bank != 0 then setPsr(saved(bank))
      put(rd,result)

  private def single(op: Int,rn: Int,rd: Int): Unit =
    val base = reg(rn)
    val pre = (op & 0x1000000) != 0
    val byte = (op & 0x400000) != 0
    val read = (op & 0x100000) != 0
    val offset = if (op & 0x2000000) == 0 then op & 4095 else shifter(op & ~0x2000000)
    val next = if (op & 0x800000) != 0 then base+offset else base-offset
    val address = if pre then next else base
    if vectorAbort(address) then return
    if read then
      val data = load(address,byte)
      put(rd,if byte then data & 255 else Integer.rotateRight(data,8*(address & 3)))
      cost += 2
    else
      store(address,if rd == 15 then packedPc(pc8+4) else regs(rd),byte)
      cost += 1
    if (!pre || (op & 0x200000) != 0) && (!read || rn != rd) then put(rn,next)

  private def block(op: Int,rn: Int): Unit =
    val read = (op & 0x100000) != 0
    val pre = (op & 0x1000000) != 0
    val up = (op & 0x800000) != 0
    val writeBack = (op & 0x200000) != 0
    val special = (op & 0x400000) != 0
    var list = op & 65535
    val size = if list == 0 then 64 else Integer.bitCount(list)*4
    if list == 0 then list = 32768
    val restore = special && read && (list & 32768) != 0
    val user = special && !restore && bank != 0
    val initial = reg(rn)
    val end = if up then initial+size else initial-size
    var addr = (if up then initial else end) + (if pre == up then 4 else 0)
    if legacy && (0 until Integer.bitCount(list)).exists(i => vectorAbort(addr+i*4)) then return
    var loadedPc = 0
    var first = true
    val update = writeBack && (!read || (list & (1 << rn)) == 0)
    while list != 0 do
      val i = Integer.numberOfTrailingZeros(list)
      val alternate = user && i < 15 && (i >= 13 || (i >= 8 && bank == 1))
      if read then
        val value = load(addr & ~3,false)
        if i == 15 then loadedPc = value
        if alternate then banks(0)(i-8) = value else put(i,value)
      else
        val value =
          if alternate then banks(0)(i-8)
          else if i == 15 then packedPc(pc8+4)
          else if i == rn && update && !first then end
          else regs(i)
        store(addr & ~3,value,false)
      cost += 1
      first = false
      addr += 4
      list &= list-1
    if update then put(rn,end)
    if read then cost += 1
    if restore then
      if legacy then restorePacked(loadedPc)
      else if bank != 0 then
        setPsr(saved(bank))
        regs(15) = pcPart(regs(15))

  private[scsnes] def stepArm(): Int =
    val address = regs(15)
    pc8 = pcPart(address+8)
    cost = 1
    // Both interrupt modes save the unexecuted instruction address + 4.
    if fiqLine && (psr & 64) == 0 then
      exception(0x11,0x1c)
      psr |= 64
      return cost
    if irqLine && (psr & 128) == 0 then
      exception(0x12,0x18)
      return cost
    // A store can change instruction RAM without changing the two words
    // already in the pipeline. Only a PC write discards those words.
    if refill then
      decode = load(address,false)
      fetched = load(pcPart(address+4),false)
      refill = false
    val op = decode
    decode = fetched
    fetched = load(pc8,false)
    regs(15) = pcPart(address+4)
    if passes(op >>> 28) then
      val rn = (op >> 16)&15
      val rd = (op >> 12)&15
      (op >>> 25)&7 match
        case 0 if (op & 0x0fc000f0) == 0x90 =>
          val accumulate = (op & 0x200000) != 0
          val product = reg(op&15)*reg((op >> 8)&15)
          val value = if accumulate then product+reg(rd) else product
          put(rn,value)
          if (op & 0x100000) != 0 then nz(value)
          cost += (if accumulate then 3 else 2)
        case 0 if (op & 0x0fb00ff0) == 0x01000090 =>
          val byte = (op & 0x400000) != 0
          val addr = reg(rn)
          if vectorAbort(addr) then return cost
          val old = load(addr,byte)
          store(addr,reg(op&15),byte)
          put(rd,if byte then old & 255 else Integer.rotateRight(old,8*(addr & 3)))
          cost += 3
        case 0 if (op & 0x90) == 0x90 => exception(0x1b,4)
        case 0 | 1 => alu(op,rn,rd)
        case 3 if (op & 16) != 0 => exception(0x1b,4)
        case 2 | 3 => single(op,rn,rd)
        case 4 => block(op,rn)
        case 5 =>
          if (op & 0x1000000) != 0 then regs(14) = packedPc(pc8-4)
          branch(pc8+((op << 8) >> 6))
        case 7 if (op & 0x1000000) != 0 => exception(0x13,8)
        case _ => exception(0x1b,4)
    cost
