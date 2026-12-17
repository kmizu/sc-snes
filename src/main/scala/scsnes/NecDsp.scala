package scsnes

import java.nio.file.{Files,Path}

enum NecBoard(val file: String,val rate: Int):
  case Dsp1 extends NecBoard("dsp1",7600000)
  case Dsp2 extends NecBoard("dsp2",7600000)
  case Dsp3 extends NecBoard("dsp3",7600000)
  case Dsp4 extends NecBoard("dsp4",7600000)
  case St010 extends NecBoard("st010",11000000)
  case St011 extends NecBoard("st011",15000000)

  def seta: Boolean = this == St010 || this == St011
  def instructions: Int = if seta then 16384 else 2048
  def words: Int = if seta then 2048 else 1024
  def size: Int = instructions*3+words*2

/** Mask ROM images are supplied by the user. No copy of them is required
  * to run the command-level DSP-1 and DSP-2 implementations. */
final class NecFirmware(val board: NecBoard,bytes: Array[Byte]):
  private val padded = !board.seta && bytes.length == 10240
  require(bytes.length == board.size || padded,s"${board.file} firmware size")
  private def u(i: Int) = bytes(i) & 255
  private val step = if padded then 4 else 3
  private val bigEndian = padded || (0 until 4).exists { i =>
    val offset = 3*i
    u(offset) == 0x97 && u(offset+1) == 0xc0 && u(offset+2) == 4*i
  }
  private def number(start: Int,n: Int): Int =
    var v = 0
    for i <- 0 until n do v |= u(start + (if bigEndian then n-1-i else i)) << (8*i)
    v
  val program = Array.tabulate(board.instructions)(i => number(i*step,3))
  val data = Array.tabulate(board.words)(i => number(board.instructions*step+2*i,2))

object NecFirmware:
  def home: Path = Path.of(sys.props.getOrElse("scsnes.firmware",Path.of(sys.props("user.home"),".sc-snes","firmware").toString))
  private def checked(path: Path,expected: Int*): Array[Byte] =
    require(expected.contains(Files.size(path)),s"Firmware size: $path")
    val in = Files.newInputStream(path)
    try in.readNBytes(expected.max+1)
    finally in.close()

  def load(board: NecBoard,dir: Path): Option[NecFirmware] =
    val names = if board == NecBoard.Dsp1 then List("dsp1b","dsp1","dsp1a") else List(board.file)
    names.iterator.flatMap { name =>
      val all = dir.resolve(name+".rom")
      val code = dir.resolve(name+".program.rom")
      val data = dir.resolve(name+".data.rom")
      if Files.isRegularFile(all) then
        Some(new NecFirmware(board,checked(all,board.size,if board.seta then board.size else 10240)))
      else if Files.isRegularFile(code) && Files.isRegularFile(data) then
        Some(new NecFirmware(board,checked(code,board.instructions*3) ++ checked(data,board.words*2)))
      else None
    }.nextOption()

/** NEC uPD77C25 and uPD96050. Each 24-bit word can operate the ALU,
  * transfer data, step both pointers, and return from a call in one clock. */
final class NecDsp(cart: Cartridge,firmware: NecFirmware) extends Expansion:
  private val kind = firmware.board
  private val pcMask = firmware.program.length-1
  private val rpMask = firmware.data.length-1
  private val ram = if kind.seta then cart.ram else new Array[Byte](512)
  private val dpMask = ram.length/2-1
  private val stack = new Array[Int](if kind.seta then 8 else 4)
  private val acc, flags = new Array[Int](2)
  private var pc, sp, dp, rp, k, l, temp, tempB, dr, sr, serial = 0
  private var phase = 0L
  private val clock = if cart.pal then 21281370 else 21477272
  def irq = false
  private def memory(i: Int): Int = (ram(2*i) & 255) | ((ram(2*i+1) & 255) << 8)

  private def port(a: Int): Int =
    val bank = (a >>> 16) & 127
    val low = a & 65535
    if kind.seta then
      if bank >= 0x60 && bank < 0x68 && low < 0x4000 then low & 1
      else if bank >= 0x68 && bank < 0x70 && low < 0x8000 then 2
      else -1
    else if cart.mapping != Mapping.LoROM then
      if bank < 32 && low >= 0x6000 && low < 0x8000 then (low >> 12) & 1 else -1
    else if cart.rom.length > 0x100000 then
      if bank >= 0x60 && bank <= 0x6f && low < 0x8000 then low >>> 14 else -1
    else if bank >= (if kind == NecBoard.Dsp4 then 0x30 else 0x20) && bank < 0x40 then
      if low >= 0x8000 then (low >> 14) & 1
      else if kind == NecBoard.Dsp2 && low >= 0x6000 then (low >> 12) & 1
      else -1
    else -1

  private def transfer(input: Int): Int =
    val high = (sr & 0x1400) == 0x1000
    val shift = if high then 8 else 0
    val value = (dr >>> shift) & 255
    if input >= 0 then dr = (dr & ~(255 << shift)) | (input << shift)
    if high || (sr & 0x400) != 0 then sr &= ~0x9000
    else sr |= 0x1000
    value

  def readHost(addr: Int,dma: Boolean): Int = port(addr) match
    case 0 => transfer(-1)
    case 1 => sr >>> 8
    case 2 => ram(addr & 4095) & 255
    case _ => -1

  def writeHost(addr: Int,value: Int): Unit = port(addr) match
    case 0 => transfer(value)
    case 1 => ()
    case 2 => ram(addr & 4095) = value.toByte
    case _ =>
      val i = cart.ramIndex(addr >>> 16,addr & 65535)
      if i >= 0 then cart.ram(i) = value.toByte

  private def source(i: Int): Int = i match
    case 0 => tempB
    case 1 | 2 => acc(i-1)
    case 3 => temp
    case 4 => dp
    case 5 => rp
    case 6 => firmware.data(rp)
    case 7 => 0x8000 - ((flags(0) >> 5) & 1)
    case 8 => sr |= 0x8000; dr
    case 9 => dr
    case 10 => sr
    case 11 | 12 => 0 // serial pins are not connected to the console
    case 13 => k
    case 14 => l
    case _ => memory(dp)

  private def load(i: Int,v: Int): Unit = i match
    case 1 | 2 => acc(i-1) = v
    case 3 => temp = v
    case 4 => dp = v & dpMask
    case 5 => rp = v & rpMask
    case 6 => dr = v; sr |= 0x8000
    case 7 => sr = (sr & 0x907c) | (v & 0x6f83)
    case 8 | 9 => serial = v
    case 10 => k = v
    case 11 => k = v; l = firmware.data(rp)
    case 12 => l = v; k = memory(dp | 64)
    case 13 => l = v
    case 14 => tempB = v
    case 15 =>
      ram(2*dp) = v.toByte
      ram(2*dp+1) = (v >>> 8).toByte
    case _ => ()

  // Bits in each flag bank follow the branch selector order C, Z, OV0, OV1, S0, S1.
  private def alu(op: Int,index: Int,p: Int): Unit =
    val x = acc(index)
    val other = flags(index ^ 1) & 1
    val value = op match
      case 1 => x | p
      case 2 => x & p
      case 3 => x ^ p
      case 4 => x-p
      case 5 => x+p
      case 6 => x-p-other
      case 7 => x+p+other
      case 8 => x-1
      case 9 => x+1
      case 10 => x ^ 65535
      case 11 => x.toShort.toInt >> 1
      case 12 => 2*x+other
      case 13 => 4*x+3
      case 14 => 16*x+15
      case _ => (x >>> 8) | (x << 8)
    val result = value & 65535
    val sign = (result >> 15) & 1
    val previous = flags(index)
    var f = (sign << 4) | (if result == 0 then 2 else 0)
    if op >= 4 && op <= 9 then
      val y = if op >= 8 then 1 else p
      val subtract = (op & 1) == 0
      val ov = ((x ^ result) & (x ^ y ^ (if subtract then 0 else 65535)) & 0x8000) != 0
      val oldOverflow = (previous & 8) != 0
      val s1 = if oldOverflow then previous & 32 else sign << 5
      f |= s1
      if value < 0 || value > 65535 then f |= 1
      if ov then f |= 4
      if (ov || oldOverflow) && !(ov && oldOverflow && s1 != sign << 5) then f |= 8
    else
      f |= sign << 5
      if op == 11 then f |= x & 1
      if op == 12 then f |= x >>> 15
    acc(index) = result
    flags(index) = f

  private def parallel(op: Int): Unit =
    val data = source((op >> 4) & 15)
    val dest = op & 15
    val action = (op >>> 16) & 15
    if action != 0 then
      val p = ((op >>> 20) & 3) match
        case 0 => memory(dp)
        case 1 => data
        case 2 => (k.toShort.toInt*l.toShort.toInt*2) >>> 16
        case _ => (k*l*2) & 65535
      alu(action,(op >>> 15) & 1,p)
    load(dest,data)
    if dest != 4 then
      val low = ((op >>> 13) & 3) match
        case 1 => dp+1
        case 2 => dp-1
        case 3 => 0
        case _ => dp
      dp = ((dp & ~15) | (low & 15)) ^ ((op >>> 5) & 0xf0)
    if dest != 5 && (op & 256) != 0 then rp = (rp-1) & rpMask
    if (op & 0x400000) != 0 then
      sp = (sp-1) & (stack.length-1)
      pc = stack(sp)

  private def branch(op: Int): Unit =
    val condition = (op >>> 13) & 511
    val target = ((op >>> 2) & 2047) | ((op & 3) << 11)
    if condition == 0 then pc = serial & pcMask
    else if (condition & 0x1be) == 0x100 then
      if (condition & 64) != 0 then
        stack(sp) = pc
        sp = (sp+1) & (stack.length-1)
      pc = (target | ((condition & 1) << 13)) & pcMask
    else
      val take = condition match
        case c if c >= 0x80 && c < 0xb0 && (c & 1) == 0 =>
          val bank = (c >>> 2) & 1
          ((flags(bank) >>> ((c-128) >>> 3)) & 1) == ((c >>> 1) & 1)
        case 0xb0 => (dp & 15) == 0
        case 0xb1 => (dp & 15) != 0
        case 0xb2 => (dp & 15) == 15
        case 0xb3 => (dp & 15) != 15
        case 0xb4 | 0xb8 => true
        case 0xbc => (sr & 0x8000) == 0
        case 0xbe => (sr & 0x8000) != 0
        case _ => false
      if take then pc = ((pc & 8192) | target) & pcMask

  def run(clocks: Int): Unit =
    phase += clocks.toLong*kind.rate
    var n = (phase/clock).toInt
    phase %= clock
    while n > 0 do
      val op = firmware.program(pc)
      pc = (pc+1) & pcMask
      (op >>> 22) match
        case 2 => branch(op)
        case 3 => load(op & 15,(op >>> 6) & 65535)
        case _ => parallel(op)
      n -= 1
