package scsnes

/** The SA-1 runs its own 65C816 on a private bus. The two CPUs see different
  * windows into shared memory and exchange requests through CCNT and SCNT. */
final class Sa1(cart: Cartridge) extends Expansion, Bus:
  val cpu = new Cpu(this)
  private val iram = new Array[Int](2048)
  private val bw = cart.ram
  private val reg = new Array[Int](256)
  reg(0) = 32
  reg(0x28) = 255
  for i <- 0 to 3 do reg(0x20+i) = i
  private var cpuWait, hostFlags, flags, h, v, hLatch, vLatch, bitPos, row = 0
  private var accumulator = 0L
  private var pendingProduct = 0L
  private var productWait = 0
  // CPU instructions are issued atomically. Locate their bus accesses within
  // the instruction so an absolute LDA includes its three fetch cycles.
  private var instructionClocks = -1
  override def idle(): Unit =
    if instructionClocks >= 0 then instructionClocks += 2
  private def accessStart = if instructionClocks < 0 then 0 else instructionClocks + stalls - 2
  private var overflow, converting, nmiSent = false
  // Host bus occupancy is recorded in master clocks and carried across
  // slices, including DMA bursts that outlast a CPU scheduling slice.
  private var romBusy, iramBusy, bwBusy, stalls = 0
  private def hostCycle(addr: Int,dma: Boolean): Unit =
    val bank = addr >> 16
    val a = addr & 65535
    if bank >= 192 || ((bank & 64) == 0 && a >= 32768) then romBusy += 8
    else if (bank & 64) == 0 && a >= 0x3000 && a < 0x3800 then iramBusy += (if dma then 8 else 6)
    else if (bank >= 64 && bank < 80) || ((bank & 64) == 0 && a >= 0x6000 && a < 0x8000) then bwBusy += 8
  private def localCycle(addr: Int): Unit =
    idle()
    val bank = addr >> 16
    val a = addr & 65535
    if bank >= 192 || ((bank & 64) == 0 && a >= 32768) then
      if romBusy > 0 then stalls += 2
    else if (bank & 64) == 0 && (a < 2048 || (a >= 0x3000 && a < 0x3800)) then
      if iramBusy > 0 then stalls += 4
    else if (bank >= 64 && bank < 128) || (a >= 0x6000 && a < 0x8000) then
      stalls += (if bwBusy > 0 then 6 else 2)
  private def word(n: Int) = reg(n) | (reg(n+1) << 8)
  private def address(n: Int) = word(n) | (reg(n+2) << 16)
  private def enabled(mask: Int) = (reg(10) & flags & mask) != 0
  def irq: Boolean = (hostFlags & reg(1) & 160) != 0
  private def readRom(a: Int): Int =
    val hi = a >= 0xc00000
    val slot = if hi then (a >> 20) & 3 else ((a >> 22) & 2) | ((a >> 21) & 1)
    val page = reg(32+slot)
    val base = if hi || page >= 128 then page & 7 else slot
    val offset = if hi then a & 0xfffff else ((a >> 1) & 0xf8000) | (a & 32767)
    if base >= 4 && cart.pack.nonEmpty then cart.pack.get.read((base << 20) | offset)
    else cart.linearRom((base << 20) | offset)

  private def bwRead(at: Int): Int = if bw.isEmpty then 255 else bw(at & (bw.length-1)) & 255
  // The host can source character DMA from either the linear mapping
  // or the 8 KiB page selected by BMAPS. Conversion uses physical offsets.
  private def readLinear(at: Int,dma: Boolean): Int =
    if bw.isEmpty then -1
    else if converting && dma then convertByte(at & 0x3ffff)
    else bwRead(at)
  private def bwWrite(at: Int,value: Int,local: Boolean): Unit =
    val idx = at & (bw.length-1)
    val permit = reg(if local then 39 else 38) >= 128 || idx >= (256 << (reg(40) & 15))
    if bw.nonEmpty && permit then bw(idx) = value.toByte
  private def bpp = if reg(63) >= 128 then 2 else 4
  private def pixel(at: Int): Int =
    val bit = at*bpp
    (bwRead(bit >> 3) >> (bit & 7)) & ((1 << bpp)-1)
  private def setPixel(at: Int,value: Int): Unit =
    val bit = at*bpp
    val mask = ((1 << bpp)-1) << (bit & 7)
    val data = (bwRead(bit >> 3) & ~mask) | ((value << (bit & 7)) & mask)
    bwWrite(bit >> 3,data,true)
  private def window(a: Int,local: Boolean): Int =
    val bank = reg(if local then 37 else 36)
    ((bank & 127) << 13) | (a & 8191)

  private def busRead(addr: Int,local: Boolean,dma: Boolean): Int =
    val a = addr & 65535
    val bank = addr >> 16
    if (bank & 64) == 0 then
      if local && a < 2048 then iram(a)
      else if a >= 0x3000 && a <= 0x37ff then iram(a & 2047)
      else if a >= 0x2300 && a <= 0x230e then
        // Check ownership before a read can latch timers or advance the bitstream.
        if local && a >= 0x2301 && a <= 0x230d || !local && a == 0x2300 then ioRead(a & 255)
        else -1
      else if a >= 0x6000 && a < 0x8000 then
        val offset = window(a,local)
        if local && reg(37) >= 128 then pixel(offset) else readLinear(offset,dma)
      else if a >= 0x8000 then
        val vector = addr & ~1
        val index = if local then vector match
          case 0xfffc => 3
          case 0xffea | 0xfffa => 5
          case 0xffee | 0xfffe => 7
          case _ => -1
        else if vector == 0xffea && (reg(9) & 16) != 0 then 12
        else if vector == 0xffee && (reg(9) & 64) != 0 then 14
        else -1
        if index < 0 then readRom(addr) else reg(index+(a & 1))
      else -1
    else if bank >= 192 then readRom(addr)
    else if bank < (if local then 0x60 else 0x50) then readLinear(addr,dma)
    else if local && bank >= 96 && bank < 128 then pixel(addr & 0xfffff)
    else -1

  private def busWrite(addr: Int,value: Int,local: Boolean): Unit =
    val bank = addr >> 16
    val a = addr & 65535
    if (bank & 64) == 0 then
      if (local && a < 2048) || (a >= 0x3000 && a < 0x3800) then
        val index = a & 2047
        if (reg(if local then 42 else 41) & (1 << (index >> 8))) != 0 then iram(index) = value
      else if a >= 0x2200 && a <= 0x225b then ioWrite(a & 255,value,local)
      else if a >= 0x6000 && a < 0x8000 then
        val offset = window(a,local)
        if local && reg(37) >= 128 then setPixel(offset,value) else bwWrite(offset,value,local)
    else if bank < (if local then 0x60 else 0x50) then bwWrite(addr,value,local)
    else if local && bank >= 96 && bank < 128 then setPixel(addr & 0xfffff,value)

  private var localBus = 255
  def read(addr: Int): Int =
    localCycle(addr)
    val data = busRead(addr,true,false)
    if data >= 0 then localBus = data & 255
    localBus
  def write(addr: Int,value: Int): Unit =
    localCycle(addr)
    localBus = value & 255
    busWrite(addr,localBus,true)
  def readHost(addr: Int,dma: Boolean): Int =
    hostCycle(addr,dma)
    busRead(addr,false,dma)
  // FastROM takes the entire slot instead of leaving a slow ROM conflict
  // for the following instruction. Keep the independent timer running.
  private[scsnes] def holdForFastRom(clocks: Int): Unit =
    releaseBus(clocks)
    if (reg(0) & 32) == 0 then timer(clocks)
  private[scsnes] def readFastRom(addr: Int): Int = busRead(addr,false,false)
  def writeHost(addr: Int,value: Int): Unit =
    hostCycle(addr,false)
    busWrite(addr,value,false)

  private def bits = ((reg(88)-1) & 15)+1
  private def streamByte(): Int =
    val a = (bitPos >>> 3) & 0xffffff
    def data(n: Int): Int =
      val pos = n & 0xffffff
      if (pos & 0x408000) == 0x008000 || pos >= 0xc00000 then readRom(pos)
      // Non-ROM blocks mirror the first LoROM bank on this port.
      else readRom(0x8000 | (pos & 0x7fff))
    val window = data(a) | (data(a+1) << 8) | (data(a+2) << 16)
    window >>> (bitPos & 7)
  private def ioRead(i: Int): Int = i match
    case 0 => (reg(9) & 95) | hostFlags
    case 1 => (reg(0) & 15) | flags
    case 2 =>
      hLatch = h/4
      vLatch = v
      hLatch & 255
    case 3 => hLatch >> 8
    case 4 => vLatch & 255
    case 5 => vLatch >> 8
    case n if n >= 6 && n <= 10 =>
      // Approximate unsettled bits by retaining the previous result.
      val result = if productWait > 0 && productWait <= accessStart then pendingProduct else accumulator
      (result >>> (8*(i-6))).toInt & 255
    case 11 => if overflow then 128 else 0
    case 12 => streamByte() & 255
    case 13 =>
      val b = (streamByte() >> 8) & 255
      if reg(88) >= 128 then bitPos += bits
      b
    case _ => 0

  private def ioWrite(i: Int,value: Int,local: Boolean): Unit =
    val both = i >= 49 && i <= 55
    val owner = (i >= 9 && i < 32) || i == 37 || i == 39 || i == 42 || i >= 48
    if !both && owner != local then return
    val prior = reg(i)
    reg(i) = value
    i match
      case 0 =>
        if (value & 32) != 0 then dmaLeft = 0
        if (prior & 32) > (value & 32) then
          cpu.reset()
          cpuWait = 0
          nmiSent = false
        flags |= value & 144
      case 2 => hostFlags &= ~(value & 160)
      case 9 => hostFlags |= value & 128
      case 11 =>
        flags &= ~(value & 240)
        if (value & 16) != 0 then nmiSent = false
      case 17 => h = 0; v = 0
      case 48 =>
        if value < 128 then
          converting = false
          dmaLeft = 0
          row = 0
      case 49 => if value >= 128 then converting = false
      case 54 | 55 =>
        val ctrl = reg(48)
        if i == 54 && (ctrl & 176) == 176 then
          converting = true
          hostFlags |= 32
        else if (ctrl & 160) == 128 && (i == 55) == ((ctrl & 4) != 0) then dma()
      case 71 | 79 if (reg(48) & 176) == 160 => convertLine()
      case 80 =>
        if (value & 2) != 0 then
          productWait = 0
          accumulator = 0L
          overflow = false
      case 84 => arithmetic()
      // https://sneslab.net/wiki/SA-1_Hardware_Behavior
      // VBD shifts immediately even in auto mode. Only the initial address is aligned.
      case 88 => bitPos += bits
      case 91 =>
        reg(88) = 0
        bitPos = (address(89) & 0xfffffe)*8
      case _ => ()

  private def arithmetic(): Unit =
    val a = word(81).toShort.toLong
    val b = word(83)
    val product = a*b.toShort
    (reg(80) & 3) match
      case 0 =>
        if productWait > 0 && productWait <= accessStart then accumulator = pendingProduct
        pendingProduct = product & 0xffffffffL
        // Five SA-1 cycles from the end of the triggering write ($2254).
        productWait = 10 + (if instructionClocks < 0 then 0 else instructionClocks + stalls)
      case 1 =>
        productWait = 0
        // Only the quotient carries the dividend's sign. The hardware
        // divider leaves the magnitude in the remainder on divide by zero.
        val magnitude = math.abs(a)
        val quotient = if b == 0 then 65535L else magnitude/b
        val remainder = if b == 0 then magnitude else magnitude%b
        accumulator = (remainder << 16) | ((if a < 0 then -quotient else quotient) & 65535L)
        reg(81) = 0; reg(82) = 0
      case _ =>
        productWait = 0
        val sum = ((accumulator << 24) >> 24) + product
        overflow = sum >= (1L << 39) || sum < -(1L << 39)
        accumulator = sum & 0xffffffffffL
    reg(83) = 0; reg(84) = 0

  private var dmaLeft, dmaSource, dmaDest, dmaRoute, dmaWait = 0
  private def dma(): Unit =
    dmaRoute = reg(48) & 7
    dmaSource = address(50)
    dmaDest = address(53)
    dmaLeft = word(56)
    dmaWait = 0
    if dmaLeft == 0 then flags |= 32

  private def transferByte(available: Int): Int =
    if dmaWait == 0 then
      val internal = iramBusy > 0
      val external = bwBusy > 0
      dmaWait = dmaRoute match
        case 0 => if internal then 6 else if romBusy > 0 then 4 else 2
        case 4 => if external then 8 else 4
        case _ => if external then 8 else if internal then 6 else 4
    val used = math.min(dmaWait,available)
    dmaWait -= used
    if dmaWait == 0 then
      dmaRoute match
        case 0 => iram(dmaDest & 2047) = readRom(dmaSource)
        case 1 => iram(dmaDest & 2047) = bwRead(dmaSource)
        case 4 if bw.nonEmpty => bw(dmaDest & (bw.length-1)) = readRom(dmaSource).toByte
        case 6 if bw.nonEmpty => bw(dmaDest & (bw.length-1)) = iram(dmaSource & 2047).toByte
        case _ => ()
      dmaSource = (dmaSource+1) & 0xffffff
      dmaDest = (dmaDest+1) & 0xffffff
      dmaLeft -= 1
      if dmaLeft == 0 then flags |= 32
    used

  private def depth = 8 >> math.min(2,reg(49) & 3)
  // Type 1: a tile boundary refills I-RAM. Later reads use the staged planes.
  private def convertByte(offset: Int): Int =
    val d = depth
    val size = 8*d
    val index = offset & (size-1)
    val dest = word(53)
    if index == 0 then
      val base = address(50)
      val tile = ((offset-base) & (bw.length-1) & 0x3ffff)/size
      val width = 1 << math.min(5,(reg(49) >> 2) & 7)
      val start = base + (tile/width)*width*size + (tile%width)*d
      var y = 0
      while y < 8 do
        var packed = 0L
        var i = 0
        while i < d do
          packed |= bwRead(start+y*width*d+i).toLong << (i*8)
          i += 1
        var plane = 0
        while plane < d do
          var result, x = 0
          while x < 8 do
            result = (result << 1) | ((packed >>> (x*d+plane)).toInt & 1)
            x += 1
          val pos = dest + (plane/2)*16 + y*2 + (plane & 1)
          iram(pos & 2047) = result
          plane += 1
        y += 1
    iram((dest+index) & 2047)
  // Type 2: BRF receives alternating groups of eight unpacked pixels.
  private def convertLine(): Unit =
    // Either terminal write clocks the converter. Its row counter selects
    // which eight pixels are sampled, independent of the triggering address.
    val start = 0x40 + (row & 1)*8
    val d = depth
    val base = (word(53) & ~(16*d-1)) + (row/8)*8*d + (row & 7)*2
    var plane = 0
    while plane < d do
      var result, x = 0
      while x < 8 do
        result = (result << 1) | ((reg(start+x) >> plane) & 1)
        x += 1
      iram((base+16*(plane/2)+(plane & 1)) & 2047) = result
      plane += 1
    row = (row+1) & 15

  private var halfTick = 0
  private def timer(clocks: Int): Unit =
    val t = reg(16)
    val linear = (t & 128) != 0
    val period = if linear then 2048 else 1364
    val end = if linear then 512 else if cart.pal then 312 else 262
    val target = if (t & 1) != 0 then (word(18) & 511)*4 else 0
    var left = (clocks+halfTick) & ~1
    halfTick = (clocks+halfTick) & 1
    while left > 0 do
      // Compare after advancing. A zero target belongs to the new line,
      // never the start of an arbitrary scheduler slice. On leaving linear
      // mode the old position may already exceed the shorter scanline.
      val step = math.min(left,if h >= period then 2 else period-h)
      val previous = h
      h += step
      left -= step
      val horizontal = target > previous && target <= h && target < period
      val rollover = h >= period
      val vertical = (t & 2) != 0
      val line = word(20) & 511
      if horizontal && (!vertical || v == line) then flags |= 64
      if rollover then
        h = 0
        v = if v+1 >= end then 0 else v+1
        if (t & 3) != 0 && target == 0 && (!vertical || v == line) then flags |= 64

  def run(clocks: Int): Unit =
    if (reg(0) & 32) != 0 then releaseBus(clocks) else execute(clocks)

  private def releaseBus(clocks: Int): Unit =
    if productWait > 0 then
      productWait = math.max(0,productWait-clocks)
      if productWait == 0 then accumulator = pendingProduct
    romBusy = math.max(0,romBusy-clocks)
    iramBusy = math.max(0,iramBusy-clocks)
    bwBusy = math.max(0,bwBusy-clocks)

  private def execute(clocks: Int): Unit =
    var left = clocks
    while left > 0 do
      // DPrio only selects concurrent execution for BW-RAM <-> I-RAM.
      // A store that starts DMA must finish before the first transfer.
      val active = dmaLeft > 0
      val parallel = (dmaRoute == 1 || dmaRoute == 6) && (reg(48) & 64) == 0
      if cpuWait == 0 && (reg(0) & 64) == 0 && (!active || parallel) then
        stepCpu()
        overlap = active && parallel
      // A sleeping CPU can become runnable before the end of this slice.
      // Stop at the next horizontal comparison or line boundary, accounting
      // for an odd master clock already consumed by the timer.
      val span =
        if cpuWait > 0 then math.min(left,cpuWait)
        else if cpu.waiting && (reg(10) & 64) != 0 && (reg(16) & 3) != 0 then
          val period = if (reg(16) & 128) != 0 then 2048 else 1364
          val target = if (reg(16) & 1) != 0 then (word(18) & 511)*4 else 0
          val next = if target > h && target < period then target else period
          math.min(left,math.max(2,next-h)-halfTick)
        else left
      val used =
        if dmaLeft > 0 && (cpuWait == 0 || overlap) then transferByte(span)
        else span
      if cpuWait > 0 then cpuWait -= used
      releaseBus(used)
      timer(used)
      left -= used

  private var overlap = false

  private def stepCpu(): Unit =
    if enabled(16) && !nmiSent then
      cpu.nmi = true
      nmiSent = true
    cpu.irq = enabled(224)
    if cpu.stopped || (cpu.waiting && !cpu.nmi && !cpu.irq) then cpuWait = 0
    else
      stalls = 0
      val before = cpu.pc
      val inRom = cpu.pb >= 0xc00000 || ((cpu.pb & 0x400000) == 0 && before >= 32768)
      instructionClocks = 0
      val cycles = cpu.step()
      instructionClocks = -1
      // Non-sequential ROM fetches discard the second prefetched byte.
      if inRom && romBusy == 0 && ((cpu.pc-before) & 65535) > 4 then stalls += 2
      cpuWait = cycles*2 + stalls
