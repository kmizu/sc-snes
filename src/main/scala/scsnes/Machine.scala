package scsnes

trait Expansion:
  def readHost(addr: Int, dma: Boolean): Int
  def writeHost(addr: Int, value: Int): Unit
  def run(clocks: Int): Unit
  def irq: Boolean
  def startDma(index: Int,source: Int,control: Int): Unit = ()
  def finishDma(): Unit = ()

/** Machine time is measured in master clocks. CPU instructions and DMA may
  * overrun a boundary; the debt carries over to the next scheduling slice. */
final class Machine(val cart: Cartridge) extends Bus:
  val wram = new Array[Byte](131072)
  val ppu = new Ppu(cart.pal)
  val apu = cart.ipl.fold(new Spc)(bytes => new Spc(bytes))
  val cpu = new Cpu(this)
  val expansion: Expansion =
    if cart.armFirmware.nonEmpty then new St018(cart,cart.armFirmware.get)
    else if cart.necFirmware.nonEmpty then new NecDsp(cart,cart.necFirmware.get)
    else if cart.cx4 then new Cx4(cart)
    else if cart.spc7110 then new Spc7110(cart)
    else if cart.obc1 then new Obc1(cart)
    else if cart.sdd1 then new Sdd1(cart)
    else if cart.superFx then new SuperFx(cart)
    else if cart.sa1 then new Sa1(cart)
    else if cart.dsp2 then new Dsp2(cart)
    else if cart.dsp1 then new Dsp1(cart)
    else null
  // Port handshakes can complete between consecutive CPU bus accesses.
  private val clockPorts = cart.armFirmware.nonEmpty || cart.spc7110 || cart.necFirmware.nonEmpty
  val lines = if cart.pal then 312 else 262
  val clock = if cart.pal then 21281370 else 21477272
  private var fieldClocks = 1364 * lines
  def frameNanos: Long = fieldClocks * 1000000000L / clock
  val pads = new Array[Int](8)
  val ports = Array.tabulate(2)(new ControllerPort(pads,_))
  private val io = Array.fill(0x400)(0)
  private var busValue, waddr, line, elapsed, waitClocks, hdma = 0
  private var audioClock = 0L
  private var aluCycles, aluShift, busCycles = 0
  private var dividing = false
  private var nmiFlag, irqFlag, inDma = false
  private val pattern = Array(Array(0),Array(0,1),Array(0,0),Array(0,0,1,1),
    Array(0,1,2,3),Array(0,1,0,1),Array(0,0),Array(0,0,1,1))
  private val transfer = Array.fill(8)(false)
  private def word(i: Int) = io(i) | (io(i+1) << 8)
  private def put(i: Int, v: Int): Unit =
    io(i) = v & 255
    io(i+1) = (v >> 8) & 255
  private def vblank = line > ppu.height
  private def hblank = elapsed < 4 || elapsed >= 1096
  private val joy = new JoypadReader(ports,io)
  // Align the first 224-line field's automatic read to H=74.5.
  private var fieldPhase = 2
  private var shortLine = false
  private def hdot = Ppu.dot(elapsed,shortLine)
  private var lineStart = 0
  private def syncJoy(): Unit =
    joy.advance(lineStart+elapsed+waitClocks+(if inDma then 0 else busCycles*6))
  // The 5A22 shifts one bit per CPU cycle. A read sees the value before
  // that cycle's shift, so software can observe a partial product or quotient.
  private def mathCycle(): Unit =
    val q = word(0x214)
    val r = word(0x216)
    if dividing then
      aluShift >>>= 1
      val subtract = r >= aluShift
      put(0x214,(q << 1) | (if subtract then 1 else 0))
      if subtract then put(0x216,r-aluShift)
    else
      if (q & 1) != 0 then put(0x216,r+aluShift)
      put(0x214,q >>> 1)
      aluShift <<= 1
    aluCycles -= 1

  private def tick(addr: Int): Unit =
    if !inDma then
      val previous = waitClocks
      busCycles += 1
      if (addr & 0x408000) != 0 then
        if addr < 0x800000 || (io(0x20d) & 1) == 0 then waitClocks += 2
      else if (addr & 0x6000) != 0x2000 then
        waitClocks += (if (addr & 0x7e00) == 0x4000 then 6 else if (addr & 0x7e00) == 0x4200 then 0 else 2)

      if clockPorts then expansion.run(6+waitClocks-previous)

  override def read(addr: Int): Int =
    tick(addr)
    val bank = addr >>> 16
    val lo = addr & 65535
    val special = if expansion != null && (bank & 0xfe) != 0x7e then expansion.readHost(addr,inDma) else -1
    busValue =
      if special >= 0 then special
      else if bank == 126 || bank == 127 then wram(addr & 131071) & 255
      else if (bank & 64) == 0 && lo < 0x6000 then
        if lo < 0x2000 then wram(lo) & 255 else readIO(lo)
      else if cart.turbo.nonEmpty then cart.turbo.get.read(addr,busValue)
      else
        val index = cart.ramIndex(bank,lo)
        if index >= 0 then cart.ram(index) & 255
        else if lo >= 0x8000 || (bank & 64) != 0 then cart.readRom(addr)
        else busValue
    if aluCycles > 0 && !inDma then mathCycle()
    busValue

  override def write(addr: Int, value: Int): Unit =
    tick(addr)
    if aluCycles > 0 && !inDma then mathCycle()
    val bank = addr >>> 16
    val lo = addr & 65535
    val v = value & 255
    busValue = v
    if bank == 126 || bank == 127 then wram(addr & 131071) = v.toByte
    else if expansion != null && ((bank & 64) != 0 || lo >= 0x4800 || (lo >= 0x2200 && lo < 0x4000)) then
      expansion.writeHost(addr,v)
    else if (bank & 64) == 0 && lo < 0x6000 then
      if lo < 0x2000 then wram(lo) = v.toByte else writeIO(lo,v)
    else
      val index = cart.ramIndex(bank,lo)
      if index >= 0 then cart.ram(index) = v.toByte

  private def readIO(reg: Int): Int = reg match
    case 0x2137 if io(0x201) < 128 => busValue
    case r if r >= 0x2134 && r <= 0x213f => ppu.read(r & 63,hdot,line,busValue)
    case r if r >= 0x2140 && r <= 0x217f =>
      syncAudioPort()
      apu.output(r & 3)
    case 0x2180 =>
      val b = wram(waddr) & 255
      waddr = (waddr+1) & 131071
      b
    case 0x2800 if cart.rtc.isDefined => (busValue & 0xf0) | cart.rtc.get.read()
    case 0x4016 | 0x4017 =>
      syncJoy()
      val i = reg & 1
      val b = ports(i).read(joy.strobe,io(0x201))
      (busValue & 0xc0) | (if i == 1 then 28 else busValue & 60) | b
    case 0x4210 =>
      val b = nmiFlag
      nmiFlag = false
      (busValue & 0x70) | 2 | (if b then 128 else 0)
    case 0x4211 =>
      val b = irqFlag
      irqFlag = false
      cpu.irq = false
      (busValue & 127) | (if b then 128 else 0)
    case 0x4212 =>
      syncJoy()
      (if vblank then 128 else 0) | (if hblank then 64 else 0) | (if joy.busy then 1 else 0) | (busValue & 62)
    case 0x4213 => io(0x201)
    case r if r >= 0x4218 && r <= 0x421f =>
      syncJoy()
      io(r & 1023)
    case r if r >= 0x4214 && r <= 0x4217 || r >= 0x4300 && r < 0x4380 => io(r & 1023)
    case _ => busValue

  private def writeIO(reg: Int, v: Int): Unit = reg match
    case r if r >= 0x2100 && r < 0x2134 => ppu.write(r & 63,v)
    case r if r >= 0x2140 && r <= 0x217f =>
      syncAudioPort()
      apu.input(r & 3) = v
    case 0x2180 =>
      wram(waddr) = v.toByte
      waddr = (waddr+1) & 131071
    case 0x2181 => waddr = (waddr & 0x1ff00) | v
    case 0x2182 => waddr = (waddr & 0x100ff) | (v << 8)
    case 0x2183 => waddr = (waddr & 65535) | ((v & 1) << 16)
    case 0x2801 => cart.rtc.foreach(_.write(v))
    case 0x4016 =>
      syncJoy()
      joy.write((v & 1) != 0)
    case r if r >= 0x4300 && r < 0x4380 => io(r & 1023) = v
    case r if r >= 0x4200 && r <= 0x420d =>
      if r <= 0x4201 then syncJoy()
      val prev = io(r & 1023)
      io(r & 1023) = v
      r match
        case 0x4200 =>
          if (v & 128) > (prev & 128) && nmiFlag then cpu.nmi = true
          if (v & 48) == 0 then
            irqFlag = false
            cpu.irq = false
        case 0x4201 => if (prev & 128) > (v & 128) then ppu.latch(hdot,line)
        case 0x4203 =>
          put(0x216,0)
          if aluCycles == 0 then
            dividing = false
            aluCycles = 8
            aluShift = v
            put(0x214,(v << 8) | io(0x202))
        case 0x4206 =>
          put(0x216,word(0x204))
          if aluCycles == 0 then
            dividing = true
            aluCycles = 16
            aluShift = v << 16
        case 0x420b => if !inDma then dma(v)
        case _ => ()
    case _ => ()

  private def moveByte(c: Int, source: Int, offset: Int): Unit =
    if clockPorts then expansion.run(8)
    val port = 0x2100 | ((io(c+1)+offset) & 255)
    // The DMA A bus cannot access B-bus registers or the DMA controls.
    // In particular, a bank-wide copy must not advance VRAM via $2139/3A.
    val lo = source & 65535
    val blocked = (source & 0x400000) == 0 && (
      (lo & 0xff00) == 0x2100 || (lo & 0xffe0) == 0x4200 || (lo & 0xff80) == 0x4300)
    // WRAM's sequential port cannot run concurrently with its A-bus pins.
    val wramConflict = port == 0x2180 &&
      ((source >>> 17) == 0x3f || ((source & 0x400000) == 0 && lo < 8192))
    if (io(c) & 128) == 0 then
      val data = if blocked then 0 else read(source)
      if !wramConflict then write(port,data)
    else
      val data = if wramConflict then 0 else read(port)
      if !blocked then write(source,data)
    waitClocks += 8
  private def dma(mask: Int): Unit =
    inDma = true
    var n = 0
    while n < 8 do
      // HDMA wins when a pending transfer on that same channel crosses
      // the next HBlank during a preceding channel's DMA.
      val preempt = waitClocks + elapsed >= 1096 && (hdma & (1 << n)) != 0
      if (mask & (1 << n)) != 0 && !preempt then
        val c = 0x300 + n*16
        val seq = pattern(io(c) & 7)
        val inc = if (io(c) & 8) != 0 then 0 else if (io(c) & 16) == 0 then 1 else -1
        val bank = io(c+4) << 16
        var a = word(c+2)
        val count = ((word(c+5)-1) & 65535)+1
        var i = 0
        if expansion != null then expansion.startDma(n,bank | a,io(c))
        while i < count do
          moveByte(c,bank | a,seq(i & (seq.length-1)))
          a = (a+inc) & 65535
          i += 1
        if expansion != null then expansion.finishDma()
        put(c+2,a)
        put(c+5,0)
        waitClocks += 8
      n += 1
    inDma = false

  private def table(c: Int): Int =
    val a = word(c+8)
    put(c+8,a+1)
    waitClocks += 8
    read((io(c+4) << 16) | a)
  private def horizontal(init: Boolean): Unit =
    if init then hdma = io(0x20c)
    hdma &= io(0x20c)
    if hdma == 0 then return
    inDma = true
    waitClocks += 18
    var n = 0
    while n < 8 do
      if (hdma & (1 << n)) != 0 then
        val c = 0x300+n*16
        val indirect = (io(c) & 64) != 0
        if init then
          put(c+8,word(c+2))
          io(c+10) = 0
        else
          if transfer(n) then
            val reg = if indirect then c+5 else c+8
            val bank = io(if indirect then c+7 else c+4) << 16
            val seq = pattern(io(c) & 7)
            var i = 0
            while i < seq.length do
              val a = word(reg)
              moveByte(c,bank | a,seq(i))
              put(reg,a+1)
              i += 1
          io(c+10) -= 1
          transfer(n) = (io(c+10) & 128) != 0
        if (io(c+10) & 127) == 0 then
          io(c+10) = table(c)
          if io(c+10) == 0 then hdma &= ~(1 << n)
          else if indirect then put(c+5,table(c) | (table(c) << 8))
          transfer(n) = true
        else waitClocks += 8
      n += 1
    inDma = false

  private def runTo(end: Int): Unit =
    elapsed += waitClocks
    waitClocks = 0
    while elapsed < end do
      if expansion != null then cpu.irq = irqFlag || expansion.irq
      busCycles = 0
      val cycles = cpu.step()
      if clockPorts && cycles > busCycles then expansion.run((cycles-busCycles)*6)
      while aluCycles > 0 && busCycles < cycles do
        mathCycle()
        busCycles += 1
      val clocks = cycles*6 + waitClocks
      waitClocks = 0
      elapsed += clocks
    if expansion != null && !clockPorts then expansion.run(end-sliceStart)
    audioTo(end)

  private var audioPosition = 0
  private var audioLimit = 0
  private def syncAudioPort(): Unit =
    // Port transfers can form an entire handshake within one CPU slice.
    // Include access clocks already charged for the current instruction.
    val time = elapsed + waitClocks + (if inDma then 0 else busCycles*6)
    // A long multi-channel DMA can extend beyond this field. PCM for
    // later fields must not be emitted into this field's buffer.
    audioTo(time.min(audioLimit))

  private def audioTo(end: Int): Unit =
    if end <= audioPosition then return
    audioClock += (end-audioPosition).toLong * 1024000
    audioPosition = end
    val quota = (audioClock / clock).toInt
    audioClock %= clock
    apu.run(quota)


  private var sliceStart = 0
  private def slice(end: Int): Unit =
    while sliceStart < end do
      val next = math.min(end,sliceStart+96)
      runTo(next)
      sliceStart = next

  def frame(render: Boolean = true): Unit =
    line = 0
    nmiFlag = false
    apu.dsp.samples = 0
    ppu.beginFrame()
    horizontal(true)
    val interlace = ppu.interlacedTiming
    val fieldLines = if interlace && !ppu.oddField then lines+1 else lines
    val short = !cart.pal && !interlace && ppu.oddField
    val long = cart.pal && interlace && ppu.oddField
    fieldClocks = 1364*fieldLines + (if short then -4 else if long then 4 else 0)
    audioLimit = fieldClocks
    lineStart = 0
    while line < fieldLines do
      shortLine = short && line == 240
      val length = if shortLine then 1360 else if long && line == 311 then 1368 else 1364
      sliceStart = 0
      elapsed += 40 // WRAM refresh
      if line == ppu.height+1 then
        nmiFlag = true
        if (io(0x200) & 128) != 0 then cpu.nmi = true
        joy.start(lineStart,fieldPhase)
        ppu.vblank()
      val mode = io(0x200) & 48
      val irqAt = if mode == 32 then 0 else (word(0x207) & 511)*4
      val matchLine = mode == 16 || line == (word(0x209) & 511)
      val fire = mode != 0 && matchLine && irqAt < length
      def request(): Unit =
        slice(irqAt)
        cpu.irq = true
        irqFlag = true
      val light = if line <= ppu.height then ports(1).beam(line) else -1
      def detect(): Unit =
        slice(light*4)
        if io(0x201) >= 128 then ppu.latch(light,line)
      if light >= 0 && light*4 < 1096 && (!fire || light*4 <= irqAt) then detect()
      if fire && irqAt < 1096 then request()
      if light >= 0 && light*4 < 1096 && fire && light*4 > irqAt then detect()
      slice(1096)
      if line > 0 && !vblank then ppu.draw(line-1,render)
      if line < ppu.height then horizontal(false)
      if light*4 >= 1096 && (!fire || light*4 <= irqAt) then detect()
      if fire && irqAt >= 1096 then request()
      if light*4 >= 1096 && fire && light*4 > irqAt then detect()
      slice(length)
      elapsed -= length
      // A port access in the last instruction may fall on the next line.
      // Keep that partial line, just as we keep the CPU's clock debt.
      audioPosition -= length
      audioLimit -= length
      lineStart += length
      joy.advance(lineStart)
      line += 1
    fieldPhase = (fieldPhase+fieldClocks)&255

  io(0x201) = 255
  io(0x202) = 255
  put(0x204,65535)
  put(0x207,511)
  put(0x209,511)
  cpu.reset()
