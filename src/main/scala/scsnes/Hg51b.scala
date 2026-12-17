package scsnes

/** HG51B S169 core. The program counter counts 16-bit instructions within
  * one cache page. All data paths except the product are 24 bits wide. */
private[scsnes] final class Hg51b:
  import Hg51b.*
  val gpr = new Array[Int](16)
  val ram = new Array[Int](3072)
  private val stack = new Array[Int](8)
  private var a, lo, hi, page, romData, ramData, ramBase, address = 0
  private var zero, negative, carry, overflow = false
  var pc, bank = 0
  var halted = true
  var crossed = false
  var busData, busAddress, pending = 0
  var busWrite = false
  var romWait, ramWait = 3

  def start(pb: Int,offset: Int): Unit =
    bank = pb & 0x7fff
    pc = offset & 255
    crossed = false
    halted = false

  private def request(reg: Int,write: Boolean): Unit =
    busAddress = address
    busWrite = write
    pending = 1+(if reg == 46 then romWait else ramWait)

  private def read(reg: Int): Int = reg match
    case 0 => a
    case 1 => hi
    case 2 => lo
    case 3 => busData
    case 8 => romData
    case 12 => ramData
    case 19 => address
    case 28 => ramBase
    case 32 => pc
    case 40 => page
    case 46 | 47 => request(reg,false); 0
    case i if i >= 96 => gpr(i & 15)
    case i if i >= 80 => constants(i-80)
    case _ => 0

  private def write(reg: Int,value: Int): Unit = reg match
    case 0 => a = value
    case 1 => hi = value
    case 2 => lo = value
    case 3 => busData = value
    case 8 => romData = value
    case 12 => ramData = value
    case 19 => address = value
    case 28 => ramBase = value
    case 32 => pc = value & 255
    case 40 => page = value & 0x7fff
    case 46 | 47 => request(reg,true)
    case i if i >= 96 => gpr(i & 15) = value
    case _ => ()

  private def nz(value: Int): Int =
    val n = value & mask
    negative = (n & 0x800000) != 0
    zero = n == 0
    n

  private def sum(x: Int,y: Int,subtract: Boolean): Int =
    val z = if subtract then x-y else x+y
    carry = if subtract then z >= 0 else z > mask
    overflow = ((~(x ^ y) & (x ^ z)) & 0x800000) != 0
    nz(z)

  private def jump(t: Int): Boolean = t match
    case 2 => true
    case 3 => zero
    case 4 => carry
    case 5 => negative
    case _ => overflow

  private def advance(): Unit =
    pc = (pc+1) & 255
    if pc == 0 then
      bank = page
      crossed = true

  /** Execute one word and return its time in chip clocks. */
  def execute(op: Int): Int =
    advance()
    val group = op >>> 10
    val field = (op >>> 8) & 3
    val imm = op & 255
    val reg = imm & 127
    def operand = if (group & 1) != 0 then imm else read(reg)
    def left = (a << shifts(field)) & mask
    var cost = 1
    group match
      case 2 | 3 | 4 | 5 | 6 | 10 | 11 | 12 | 13 | 14 =>
        if jump(group & 7) then
          if group >= 10 then
            System.arraycopy(stack,0,stack,1,7)
            stack(0) = (bank << 8) | pc
          if field >= 2 then bank = page
          pc = imm
          cost = 3
      case 7 => cost += pending
      case 9 =>
        val flag = field match
          case 0 => overflow
          case 1 => carry
          case 2 => zero
          case _ => negative
        if flag == ((imm & 1) != 0) then
          advance()
          cost = 2
      case 15 =>
        pc = stack(0) & 255
        bank = stack(0) >>> 8
        System.arraycopy(stack,1,stack,0,7)
        stack(7) = 0
        cost = 3
      case 16 => address = (address+1) & mask
      case 18 | 19 => sum(operand,left,true)
      case 20 | 21 => sum(left,operand,true)
      case 22 =>
        if field == 1 then a = nz(a.toByte.toInt)
        if field == 2 then a = nz(a.toShort.toInt)
      case 24 | 25 =>
        field match
          case 0 => a = operand
          case 1 => busData = operand
          case 2 => address = operand
          case _ => page = if group == 25 then imm else gpr(imm & 15) & 0x7fff
      case 26 | 27 | 58 | 59 if field < 3 =>
        val raw = (if (group & 1) == 0 then a else ramBase+imm) & 4095
        val i = if raw >= 3072 then raw-1024 else raw
        val shift = 8*field
        if group >= 58 then ram(i) = (ramData >>> shift) & 255
        else ramData = (ramData & ~(255 << shift)) | (ram(i) << shift)
      case 28 => romData = table(a & 1023)
      case 29 => romData = table(op & 1023)
      case 31 =>
        if field == 0 then page = (page & 0x7f00) | imm
        if field == 1 then page = (page & 255) | ((imm & 127) << 8)
      case 32 | 33 => a = sum(left,operand,false)
      case 34 | 35 => a = sum(operand,left,true)
      case 36 | 37 => a = sum(left,operand,true)
      case 38 | 39 =>
        val product = signed(a).toLong*signed(operand)
        lo = product.toInt & mask
        hi = (product >>> 24).toInt & mask
      case 40 | 41 => a = nz(~(left ^ operand))
      case 42 | 43 => a = nz(left ^ operand)
      case 44 | 45 => a = nz(left & operand)
      case 46 | 47 => a = nz(left | operand)
      case 48 | 49 | 50 | 51 | 52 | 53 | 54 | 55 =>
        val n = operand & 31
        val s = if n > 24 then 0 else n
        a = nz((group >> 1) match
          case 24 => a >>> s
          case 25 => signed(a) >> s
          case 26 => (a >>> s) | (a << (24-s))
          case _ => a << s)
      case 56 =>
        if field == 0 then write(reg,a)
        if field == 1 then write(reg,busData)
      case 60 =>
        val old = a
        a = gpr(imm & 15)
        gpr(imm & 15) = old
      case 62 => a = 0; page = 0; ramData = 0; ramBase = 0
      case 63 => halted = true
      case _ => ()
    cost

private[scsnes] object Hg51b:
  private val mask = 0xffffff
  private def signed(v: Int): Int = (v << 8) >> 8
  private val shifts = Array(0,1,8,16)
  private val constants = Array(0,mask,0x00ff00,0xff0000,0x00ffff,0xffff00,0x800000,0x7fffff,
    0x008000,0x007fff,0xff7fff,0xffff7f,0x010000,0xfeffff,0x000100,0x00feff)

  // Internally addressed as 1024 24-bit words. At 45 degrees tan is exactly 1.
  private val table = Array.tabulate(1024) { i =>
    val k = i & 127
    val angle = math.Pi*k/256
    val value = (i >>> 7) match
      case 0 | 1 => if i == 0 then mask else 0x800000/i
      case 2 | 3 => (0x100000*math.sqrt(i-256)).toInt
      case 4 => (0x1000000*math.sin(angle)).toInt
      case 5 => (0x1000000*math.asin(k/128.0)/math.Pi).toInt
      case 6 => if k == 64 then 65536 else (65536*math.tan(angle)).toInt
      case _ => (0x1000000*math.cos(angle)).toInt
    math.min(mask,value)
  }
