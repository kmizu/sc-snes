package scsnes

/** Epson SPC7110. Register offsets below are relative to $4800. */
final class Spc7110(cart: Cartridge) extends Expansion:
  private val r = new Array[Int](64)
  r(0x32) = 1
  r(0x33) = 2
  private val mb = 1 << 20
  private val romBytes = cart.rom.length
  // Expanded images can append a second program bank after the 4 MiB data chip.
  private val dataBytes = math.min(4*mb,math.max(0,romBytes-mb))
  private var mode, source, tilePos, currentRow, decoderDelay, mathDelay = 0
  private var product, remainder = 0
  private var divide = false
  private var decoder: Spc7110Decoder = null
  private val tile = new Array[Int](32)

  def irq = false

  private def word(i: Int): Int = r(i) | (r(i+1) << 8)
  private def put(i: Int,v: Int): Unit =
    r(i) = v & 255
    r(i+1) = (v >>> 8) & 255
  private def ptr(i: Int): Int = word(i) | (r(i+2) << 16)
  private def base(v: Int): Unit =
    put(0x11,v)
    r(0x13) = (v >>> 16) & 255

  private def data(addr: Int): Int =
    val size = r(0x34) & 3
    if dataBytes == 0 || (size < 3 && (addr & 0x400000) != 0) then 0
    else
      val offset = addr & ((mb << size)-1)
      cart.rom(mb + Cartridge.mirror(offset,dataBytes)) & 255

  private def mapped(addr: Int): Int =
    val window = (addr >>> 20) & 3
    val low = addr & 0xfffff
    if window == 0 then cart.linearRom(low)
    else if window == 1 && (r(0x34) & 4) != 0 then
      cart.linearRom(if romBytes > 5*mb then 5*mb+low else low)
    else data((r(0x30+window) << 20) | low)

  def readHost(addr: Int,dma: Boolean): Int =
    val bank = addr >>> 16
    val low = addr & 65535
    if bank == 0x50 then output()
    else if bank == 0x58 then 0
    else if bank >= 0xc0 then mapped(addr)
    else if (bank & 64) != 0 then -1
    else if low >= 0x8000 then mapped(addr)
    else if low >= 0x6000 then
      if (r(0x30) & 128) == 0 then 0 else cart.ram(addr & 8191) & 255
    else if low >= 0x4800 && low < 0x4840 then readRegister(low & 63)
    else if low >= 0x4840 && low <= 0x4842 then cart.epson.fold(-1)(_.read(low & 3))
    else -1

  def writeHost(addr: Int,v: Int): Unit =
    if (addr & 0x400000) == 0 then
      val low = addr & 65535
      if low >= 0x6000 && low < 0x8000 && (r(0x30) & 128) != 0 then cart.ram(low & 8191) = v.toByte
      else if low >= 0x4800 && low < 0x4840 then writeRegister(low & 63,v)
      else if low >= 0x4840 && low <= 0x4842 then cart.epson.foreach(_.write(low & 3,v))

  private def readRegister(i: Int): Int = i match
    case 0 => output()
    case 0x10 =>
      val result = r(i)
      val step = if (r(0x18) & 1) == 0 then 1 else extend(word(0x16),4)
      if (r(0x18) & 16) != 0 then put(0x14,word(0x14)+step)
      else base(ptr(0x11)+step)
      prefetch()
      result
    case 0x1a => adjust(3); 0
    case _ => r(i)

  private def writeRegister(i: Int,v: Int): Unit = i match
    case 4 =>
      r(4) = v
      val entry = ptr(1)+4*v
      mode = data(entry)
      source = (data(entry+1) << 16) | (data(entry+2) << 8) | data(entry+3)
    case 6 =>
      r(6) = v
      r(12) = 0
      decoderDelay = 21
    case 11 => r(i) = v & 3
    case 0x13 => r(i) = v; prefetch()
    case 0x14 => r(i) = v; adjust(1)
    case 0x15 =>
      r(i) = v
      if (r(0x18) & 2) != 0 then prefetch()
      adjust(2)
    case 0x18 => r(i) = v & 127; prefetch()
    case 0x25 | 0x27 =>
      r(i) = v
      calculate(i == 0x27)
    case 0x2e => r(i) = v & 1
    case 0x30 => r(i) = v & 0x87
    case 0x31 | 0x32 | 0x33 | 0x34 => r(i) = v & 7
    case 1 | 2 | 3 | 5 | 7 | 9 | 10 | 0x11 | 0x12 | 0x16 | 0x17 |
         0x20 | 0x21 | 0x22 | 0x23 | 0x24 | 0x26 => r(i) = v
    case _ => ()

  private def extend(n: Int,flag: Int) = if (r(0x18) & flag) == 0 then n else n.toShort.toInt
  private def prefetch(): Unit =
    val offset = if (r(0x18) & 2) == 0 then 0 else extend(word(0x14),8)
    r(0x10) = data(ptr(0x11)+offset)

  private def adjust(trigger: Int): Unit =
    if (r(0x18) >>> 5) == trigger then
      base(ptr(0x11)+extend(word(0x14),8))
      prefetch()

  private def begin(): Unit =
    if mode > 2 then return
    decoder = new Spc7110Decoder(mode,source,data)
    var skip = if (r(11) & 2) == 0 then 0 else word(5)
    while skip > 0 do
      decoder.row()
      skip -= 1
    currentRow = decoder.row()
    tilePos = 0
    r(12) = 128

  private def output(): Int =
    put(9,word(9)-1)
    if r(12) == 0 then return 0
    val depth = decoder.depth
    if tilePos == 0 then
      val stride = if (r(11) & 1) == 0 then 1 else r(7)
      var y = 0
      while y < 8 do
        if depth == 1 then tile(y) = currentRow
        else
          tile(2*y) = currentRow & 255
          tile(2*y+1) = (currentRow >>> 8) & 255
          if depth == 4 then
            tile(16+2*y) = (currentRow >>> 16) & 255
            tile(17+2*y) = currentRow >>> 24
        var n = stride
        while n > 0 do
          currentRow = decoder.row()
          n -= 1
        y += 1
    val value = tile(tilePos)
    tilePos = (tilePos+1) & (8*depth-1)
    value

  private def calculate(isDivision: Boolean): Unit =
    divide = isDivision
    val signed = r(0x2e) != 0
    def operand(i: Int) = if signed then word(i).toShort.toInt else word(i)
    if divide then
      val bits = word(0x20) | (word(0x22) << 16)
      val dividend = if signed then bits.toLong else Integer.toUnsignedLong(bits)
      val divisor = operand(0x26)
      product = if divisor == 0 then 0 else (dividend/divisor).toInt
      remainder = if divisor == 0 then bits else (dividend%divisor).toInt
    else product = operand(0x20)*operand(0x24)
    mathDelay = if divide then 41 else 31
    r(0x2f) = if divide then 128 else 129

  private val clock = cart.epson.orNull
  def run(clocks: Int): Unit =
    if clock != null then clock.run(clocks)
    if mathDelay > 0 then
      mathDelay -= clocks
      if mathDelay <= 0 then
        put(0x28,product)
        put(0x2a,product >>> 16)
        if divide then put(0x2c,remainder)
        r(0x2f) &= 1
    if decoderDelay > 0 then
      decoderDelay -= clocks
      if decoderDelay <= 0 then begin()
