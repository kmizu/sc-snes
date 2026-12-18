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
final class Machine(val cart: Cartridge, receiverClock: java.time.Clock) extends Bus:
  def this(cart: Cartridge) = this(cart,java.time.Clock.systemDefaultZone())
  val wram = new Array[Byte](131072)
  val ppu = new Ppu(cart.pal)
  val apu = cart.ipl.fold(new Spc)(bytes => new Spc(bytes))
  val cpu = new Cpu(this)
  private val bs = cart.bs.map(new Satellaview(cart,_)).orNull
  private var receiver: BsReceiver = null
  def connectReceiver(enabled: Boolean): Unit =
    if enabled || bs != null then
      if receiver == null then
        receiver = new BsReceiver(cart.channels,receiverClock)
        // Direct entry bypasses the BS-X BIOS receiver setup.
        if cart.bs.exists(_.direct.nonEmpty) then receiver.write(0x2194,1)
    else closeReceiver()
  def closeReceiver(): Unit =
    if receiver != null then receiver.close()
    receiver = null
  connectReceiver(false)
  val expansion: Expansion =
    if cart.gb.nonEmpty then new SuperGameBoy(cart.gb.get,cart.pal,apu,wram)
    else if cart.armFirmware.nonEmpty then new St018(cart,cart.armFirmware.get)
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
  private val sa1Bus = expansion match
    case chip: Sa1 => chip
    case _ => null
  // Port handshakes can complete between consecutive CPU bus accesses.
  private val clockPorts = cart.sa1 || cart.armFirmware.nonEmpty || cart.spc7110 || cart.necFirmware.nonEmpty
  val lines = if cart.pal then 312 else 262
  val clock = if cart.pal then 21281370 else 21477272
  private var fieldClocks = 1364 * lines
  def frameNanos: Long = fieldClocks * 1000000000L / clock
  val pads = new Array[Int](8)
  val ports = Array.tabulate(2)(new ControllerPort(pads,_,() => ppu.height))
  private val io = Array.fill(0x400)(0)
  java.util.Arrays.fill(io,0x300,0x380,255)
  // Each DMA channel decodes twelve bytes. F aliases B and C..E
  // have no storage, so reads retain the CPU's memory data register.
  private def dmaRegister(addr: Int): Int =
    (addr & 15) match
      case 12 | 13 | 14 => -1
      case 15 => (addr & 1023)-4
      case _ => addr & 1023
  private var busValue, waddr, line, elapsed, waitClocks, hdma = 0
  private var audioClock = 0L
  private var aluCycles, aluShift, busCycles = 0
  private var dividing = false
  private var inDma = false
  private var hRequest = Int.MaxValue
  private var rendered, video = false
  private def finishLine(): Unit =
    if !rendered && line > 0 && !vblank then
      ppu.finish(line,video)
      rendered = true
  private var pendingH, setupH = false
  private var dmaOffset, dmaMask, dmaIndex, dmaTime = 0
  private var dmaChannel = -1
  private var running, dmaStarted, resume = false
  private def dmaPhase(at: Int) = (fieldPhase-2+lineStart+at)&7
  private val events = new Interrupts
  private var lineLength = 1364
  private var frameLines = lines
  private var refreshAt = Int.MaxValue
  private var lastCycle, checked = 0
  private var polledIrq, polledNmi = false
  // Keep the level at the start of the last CPU cycle. A cartridge
  // register access in that cycle may itself acknowledge or enable IRQ.
  private var cartridgeIrq = false
  private inline def sampleCartridge(): Unit =
    cartridgeIrq = expansion != null && expansion.irq
  private var lockAt = -1
  private def cycleTime = elapsed+waitClocks+(if inDma then dmaOffset else busCycles*6)
  private def readTime = cycleTime-(if inDma then 0 else 4)
  // Cartridge processors keep running while the host bus is unavailable.
  // Payload slots are clocked separately by moveByte and table.
  private def stall(clocks: Int): Unit =
    waitClocks += clocks
    if clockPorts then expansion.run(clocks)
  // Five eight-clock refresh slots clock the arithmetic unit even when
  // the CPU is suspended. Charge the stall to the current bus owner.
  private def dramRefresh(cpuCycle: Boolean): Unit =
    refreshAt = Int.MaxValue
    if cpuCycle then stall(40)
    else
      elapsed += 40
      if clockPorts then expansion.run(40)
    var slots = 5
    while slots > 0 && aluCycles > 0 do
      mathCycle()
      slots -= 1
  private def refresh(at: Int): Unit =
    if at >= refreshAt then
      dramRefresh(true)
  private def poll(at: Int): Unit =
    events.advance(lineStart+at)
    polledIrq = lockAt != at && events.irq
    if lockAt != at then polledNmi = events.takeNmi() || polledNmi
    checked = at
  private def beforeRegister(at: Int): Unit =
    if !inDma then poll(lastCycle)
    events.advance(lineStart+at)
  private def horizontalClock(at: Int) = if at >= lineLength then at-lineLength else at
  private def verticalLine(at: Int) = if at < lineLength then line else if line+1 == frameLines then 0 else line+1
  private val pattern = Array(Array(0),Array(0,1),Array(0,0),Array(0,0,1,1),
    Array(0,1,2,3),Array(0,1,0,1),Array(0,0),Array(0,0,1,1))
  private val transfer = Array.fill(8)(false)
  private def word(i: Int) = io(i) | (io(i+1) << 8)
  private def put(i: Int, v: Int): Unit =
    io(i) = v & 255
    io(i+1) = (v >> 8) & 255
  private def vblank = line > ppu.height
  private val joy = new JoypadReader(ports,io)
  // Align the first 224-line field's automatic read to H=74.5.
  private var fieldPhase = 2
  private var shortLine = false
  private def hdot(at: Int) = Ppu.dot(horizontalClock(at),shortLine && at < lineLength)
  private var lineStart = 0
  private def syncJoy(): Unit =
    joy.advance(lineStart+cycleTime)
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

  // HDMA waits for the current CPU cycle and one more before taking
  // ownership of the bus. On return the CPU resumes on a cycle boundary.
  private def completedH(): Unit =
    if setupH then
      setupH = false
      hRequest = 1104
      pendingH = false
    else hRequest = Int.MaxValue

  private def arbitrate(speed: Int): Unit =
    // DMA can suspend an instruction after its opcode fetch. Inhibit
    // interrupt polling only on the bus cycle that regains ownership.
    var regained = resume
    if resume then
      stall(speed-dmaTime%speed)
      resume = false
    val now = cycleTime
    refresh(now)
    if now >= hRequest then
      if (hdma & io(0x20c)) == 0 then completedH()
      else if !pendingH then pendingH = true
      else
        val before = waitClocks
        stall(8-dmaPhase(now))
        dmaOffset = busCycles*6
        horizontal(setupH)
        completedH()
        stall(speed-(waitClocks-before)%speed)
        regained = true
    if regained then lockAt = cycleTime

  override def idle(): Unit =
    arbitrate(6)
    sampleCartridge()
    lastCycle = cycleTime
    busCycles += 1
    if aluCycles > 0 then mathCycle()
    if clockPorts then expansion.run(6)

  private def tick(addr: Int,fastSa1: Boolean = false): Unit =
    if !inDma then
      val speed =
        if (addr & 0x408000) != 0 then
          if addr < 0x800000 || (io(0x20d) & 1) == 0 then 8 else 6
        else if (addr & 0x7e00) == 0x4000 then 12
        else if (addr & 0x6000) == 0x2000 || (addr & 0x6000) == 0x4000 then 6
        else 8
      arbitrate(speed)
      sampleCartridge()
      lastCycle = cycleTime
      busCycles += 1
      waitClocks += speed-6
      if fastSa1 then sa1Bus.holdForFastRom(speed)
      else if clockPorts then expansion.run(speed)

  override def read(addr: Int): Int =
    val fastSa1 = sa1Bus != null && !inDma && addr >= 0x800000 &&
      (addr & 0x408000) != 0 && (io(0x20d) & 1) != 0
    tick(addr,fastSa1)
    val bank = addr >>> 16
    val lo = addr & 65535
    val special =
      if (bank & 0xfe) == 0x7e then -1
      else if fastSa1 then sa1Bus.readFastRom(addr)
      else
        val slot = if bs == null then -1 else bs.access(addr,busValue,-1)
        if slot < 0 && expansion != null then expansion.readHost(addr,inDma) else slot
    busValue =
      if special >= 0 then special
      else if bank == 126 || bank == 127 then wram(addr & 131071) & 255
      else if (bank & 64) == 0 && lo < 0x6000 then
        if lo < 0x2000 then wram(lo) & 255 else readIO(lo)
      else if cart.turbo.nonEmpty then cart.turbo.get.read(addr,busValue)
      // SA-1 and GSU decoders own the whole cartridge map. Unselected
      // banks must not fall through to ordinary LoROM or SRAM mirrors.
      else if cart.sa1 || cart.superFx then busValue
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
    val previous = busValue
    busValue = v
    if bank == 126 || bank == 127 then wram(addr & 131071) = v.toByte
    else if bs != null && bs.access(addr,busValue,v) >= 0 then ()
    else if expansion != null && ((bank & 64) != 0 || lo >= 0x4800 || (lo >= 0x2200 && lo < 0x4000)) then
      expansion.writeHost(addr,v)
    else if (bank & 64) == 0 && lo < 0x6000 then
      if lo < 0x2000 then wram(lo) = v.toByte else writeIO(lo,v,previous)
    else
      val index = cart.ramIndex(bank,lo)
      if index >= 0 then cart.ram(index) = v.toByte

  private def readIO(reg: Int): Int = reg match
    case 0x2137 if io(0x201) < 128 => busValue
    case r if r >= 0x2100 && r <= 0x213f =>
      if running && readTime >= lineLength then
        finishLine()
        ppu.endLine(line)
      ppu.readAt(r & 63,hdot(readTime),verticalLine(readTime),busValue,io(0x201) >= 128,video)
    case r if r >= 0x2140 && r <= 0x217f =>
      syncAudioPort()
      apu.output(r & 3)
    case 0x2180 =>
      val b = wram(waddr) & 255
      waddr = (waddr+1) & 131071
      b
    case r if r >= 0x2188 && r <= 0x2199 && receiver != null => receiver.read(r)
    case r if r >= 0x219a && r <= 0x219f && receiver != null => if r == 0x219a then 16 else 0
    case 0x2800 if cart.rtc.isDefined => (busValue & 0xf0) | cart.rtc.get.read()
    case 0x4016 | 0x4017 =>
      syncJoy()
      val i = reg & 1
      val b = ports(i).read(joy.strobe,io(0x201))
      (busValue & 0xc0) | (if i == 1 then 28 else busValue & 60) | b
    case 0x4210 =>
      beforeRegister(readTime)
      val b = events.readNmi()
      (busValue & 0x70) | 2 | (if b then 128 else 0)
    case 0x4211 =>
      beforeRegister(readTime)
      val b = events.readIrq()
      (busValue & 127) | (if b then 128 else 0)
    case 0x4212 =>
      syncJoy()
      val h = horizontalClock(readTime)
      (if verticalLine(readTime) > ppu.height then 128 else 0) | (if h < 4 || h >= 1096 then 64 else 0) | (if joy.busy then 1 else 0) | (busValue & 62)
    case 0x4213 => io(0x201)
    case r if r >= 0x4218 && r <= 0x421f =>
      syncJoy()
      io(r & 1023)
    case r if r >= 0x4214 && r <= 0x4217 => io(r & 1023)
    case r if r >= 0x4300 && r < 0x4380 =>
      val index = dmaRegister(r)
      if index < 0 then busValue else io(index)
    case _ => busValue

  private def writeIO(reg: Int, v: Int,previous: Int): Unit = reg match
    case r if r >= 0x2100 && r < 0x2134 =>
      val t = cycleTime
      if !running then ppu.write(r & 63,v,0)
      else
        if t >= lineLength then
          finishLine()
          ppu.endLine(line)
        if r == 0x2133 then beforeRegister(t)
        ppu.writeAt(r & 63,v,hdot(t),verticalLine(t),video,previous)
        if r == 0x2133 then
          events.setVblank(ppu.height+1)
          joy.setVblank(lineStart+t,ppu.height+1,fieldPhase)
    case r if r >= 0x2140 && r <= 0x217f =>
      syncAudioPort()
      apu.writeInput(r & 3,v,audioClock*2 >= clock)
    case 0x2180 =>
      wram(waddr) = v.toByte
      waddr = (waddr+1) & 131071
    case 0x2181 => waddr = (waddr & 0x1ff00) | v
    case 0x2182 => waddr = (waddr & 0x100ff) | (v << 8)
    case 0x2183 => waddr = (waddr & 65535) | ((v & 1) << 16)
    case r if r >= 0x2188 && r <= 0x2199 && receiver != null =>
      if r == 0x2197 || r == 0x2199 then syncAudioPort()
      receiver.write(r,v)
    case 0x2801 => cart.rtc.foreach(_.write(v))
    case 0x4016 =>
      syncJoy()
      joy.write((v & 1) != 0)
    case r if r >= 0x4300 && r < 0x4380 =>
      val index = dmaRegister(r)
      if index >= 0 then io(index) = v
    case r if r >= 0x4200 && r <= 0x420d =>
      if r <= 0x4201 then syncJoy()
      val prev = io(r & 1023)
      io(r & 1023) = v
      r match
        case 0x4200 =>
          joy.controlChanged()
          beforeRegister(cycleTime)
          events.setMode(v)
          lockAt = cycleTime
        case 0x4207 | 0x4208 | 0x4209 | 0x420a =>
          beforeRegister(cycleTime)
          events.setTimers(word(0x207),word(0x209))
        case 0x4201 => if (prev & 128) > (v & 128) then ppu.latch(hdot(cycleTime),verticalLine(cycleTime))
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
        case 0x420b if !inDma =>
          dmaMask = v
          // Direct bus clients have no processor driving the scheduler.
          if !running then
            dmaOffset = busCycles*6
            while dmaMask != 0 do dmaSlot()
        case _ => ()
    case _ => ()

  private def blockedA(source: Int): Boolean =
    val lo = source & 65535
    (source & 0x400000) == 0 && (
      (lo & 0xff00) == 0x2100 || (lo & 0xfe00) == 0x4000 || (lo & 0xffe0) == 0x4200 || (lo & 0xff80) == 0x4300)

  private def moveByte(c: Int, source: Int, offset: Int): Unit =
    if clockPorts then expansion.run(8)
    val port = 0x2100 | ((io(c+1)+offset) & 255)
    val blocked = blockedA(source)
    val lo = source & 65535
    // WRAM's sequential port cannot run concurrently with its A-bus pins.
    val wramConflict = port == 0x2180 &&
      ((source >>> 17) == 0x3f || ((source & 0x400000) == 0 && lo < 8192))
    waitClocks += 4
    if (io(c) & 128) == 0 then
      // The A-bus read and B-bus write share a DMA slot. INIDISP
      // sees the byte from before this transfer during its write pulse.
      val previous = busValue
      val data = if blocked then 0 else read(source)
      if !wramConflict then
        busValue = previous
        write(port,data)
    else
      val data = if wramConflict then 0 else read(port)
      if !blocked then write(source,data)
    waitClocks += 4
  private def finishChannel(): Unit =
    if expansion != null then expansion.finishDma()
    dmaMask &= ~(1 << dmaChannel)
    dmaChannel = -1

  private def dmaSlot(): Unit =
    inDma = true
    if dmaChannel < 0 then
      dmaChannel = Integer.numberOfTrailingZeros(dmaMask)
      val c = 0x300+16*dmaChannel
      dmaIndex = 0
      if expansion != null then expansion.startDma(dmaChannel,(io(c+4)<<16) | word(c+2),io(c))
      stall(8)
    else
      val c = 0x300+16*dmaChannel
      val control = io(c)
      val seq = pattern(control & 7)
      val a = word(c+2)
      moveByte(c,(io(c+4)<<16) | a,seq(dmaIndex & (seq.length-1)))
      dmaIndex += 1
      if (control & 8) == 0 then put(c+2,a+(if (control & 16) == 0 then 1 else -1))
      put(c+5,word(c+5)-1)
      if word(c+5) == 0 then finishChannel()
    inDma = false

  // A DMA is a sequence of bus slots, not a single instruction. Yield
  // between slots for refresh, HDMA, scanline rendering and APU work.
  private def runDma(end: Int): Unit =
    if !dmaStarted then
      busCycles = 0
      cpu.prefetch()
      elapsed += waitClocks+6
      dmaTime = 8-dmaPhase(elapsed)+8
      elapsed += dmaTime
      if clockPorts then expansion.run(dmaTime)
      waitClocks = 0
      dmaStarted = true
      dmaOffset = 0
    while elapsed < end && dmaMask != 0 do
      if elapsed >= refreshAt then
        dramRefresh(false)
      else
        if hRequest != Int.MaxValue && elapsed >= hRequest+16 then
          val active = (hdma & io(0x20c)) != 0
          horizontal(setupH)
          completedH()
          // Returning the bus to a suspended channel costs a slot. This
          // also covers the HDMA table's terminating (no-data) line.
          if active && dmaMask != 0 then stall(8)
        else dmaSlot()
        dmaTime += waitClocks
        elapsed += waitClocks
        waitClocks = 0
    if dmaMask == 0 then
      dmaStarted = false
      resume = true

  private def table(c: Int,consume: Boolean = true): Int =
    val a = word(c+8)
    val source = (io(c+4) << 16) | a
    if consume then put(c+8,a+1)
    if clockPorts then expansion.run(8)
    waitClocks += 4
    if blockedA(source) then busValue = 0 else read(source)
    waitClocks += 4
    busValue
  private def horizontal(init: Boolean): Unit =
    val channels = hdma & io(0x20c)
    if channels == 0 then return
    // Setup primes the first transfer on every channel, but only
    // enabled channels reload their table address and line counter.
    if init then java.util.Arrays.fill(transfer,true)
    if dmaStarted then
      if dmaChannel >= 0 && (channels & (1 << dmaChannel)) != 0 then finishChannel()
      dmaMask &= ~channels
    inDma = true
    stall(8)
    // An instruction can cross both the last active pixel and the HDMA
    // request before control returns to the scanline scheduler.
    if !init then finishLine()
    // Transfer on every active channel before fetching any new descriptors.
    var n = 0
    while n < 8 do
      if (channels & (1 << n)) != 0 then
        val c = 0x300+n*16
        if init then
          put(c+8,word(c+2))
          io(c+10) = 0
        else
          if transfer(n) then
            val indirect = (io(c) & 64) != 0
            val reg = if indirect then c+5 else c+8
            val bank = io(if indirect then c+7 else c+4) << 16
            val seq = pattern(io(c) & 7)
            var i = 0
            while i < seq.length do
              val a = word(reg)
              moveByte(c,bank | a,seq(i))
              put(reg,a+1)
              i += 1
          io(c+10) = (io(c+10)-1)&255
          transfer(n) = (io(c+10) & 128) != 0
      n += 1
    n = 0
    while n < 8 do
      if (channels & (1 << n)) != 0 then
        val c = 0x300+n*16
        if (io(c+10) & 127) == 0 then
          io(c+10) = table(c)
          val done = io(c+10) == 0
          if done then hdma &= ~(1 << n)
          if (io(c) & 64) != 0 then
            val low = table(c)
            if done && (channels >> (n+1)) == 0 then put(c+5,low << 8)
            else put(c+5,low | (table(c) << 8))
          transfer(n) = !done
        // Even when the line counter is still active the bus performs
        // a read. A streaming cartridge observes it, but A2A stays put.
        else table(c,consume=false)
      n += 1
    inDma = false

  private def runTo(end: Int): Unit =
    elapsed += waitClocks
    waitClocks = 0
    while elapsed < end do
      if dmaMask != 0 || dmaStarted then runDma(end)
      else stepCpu()
    if expansion != null && !clockPorts then expansion.run(end-sliceStart)
    if receiver != null then receiver.run(end-sliceStart)
    audioTo(end)

  private def stepCpu(): Unit =
    busCycles = 0
    checked = -1
    lockAt = -1
    polledNmi = false
    val masked = (cpu.p & 4) != 0
    val instructionCycles = cpu.step()
    // WAI loops on single six-clock idle cycles. Its final idle only
    // happens once an interrupt has been seen, even if I masks the IRQ.
    val waiting = cpu.waiting && !cpu.stopped
    if waiting then idle()
    var cycles = if waiting then busCycles else instructionCycles
    // Let an independently clocked chip assert IRQ during earlier idle
    // cycles, before sampling the final (possibly discarded fetch) cycle.
    if clockPorts then
      while cycles > busCycles+1 do idle()
    if cycles > busCycles then
      if resume || cycleTime+(cycles-busCycles-1)*6 >= hRequest then
        while cycles > busCycles do idle()
      else
        lastCycle = elapsed+waitClocks+(cycles-1)*6
        refresh(lastCycle)
        sampleCartridge()
    if checked != lastCycle then poll(lastCycle)
    val irq = polledIrq || (lockAt != lastCycle && cartridgeIrq)
    if waiting && (polledNmi || irq) then
      cpu.waiting = false
      idle()
      cycles += 1
    cpu.nmi = polledNmi
    val maskAtPoll = cpu.opcode match
      case 0x58 | 0x78 | 0x28 | 0xc2 | 0xe2 => masked
      case _ => (cpu.p & 4) != 0
    cpu.sampledIrq = irq && !maskAtPoll
    // An accepted interrupt converts the idle half of a two-cycle
    // implied instruction into an extra (discarded) opcode fetch.
    if (cpu.nmi || cpu.sampledIrq) && cycles == 2 && busCycles == 1 then
      read(cpu.pb | cpu.pc)
    if clockPorts && cycles > busCycles then expansion.run((cycles-busCycles)*6)
    while aluCycles > 0 && busCycles < cycles do
      mathCycle()
      busCycles += 1
    val clocks = cycles*6 + waitClocks
    waitClocks = 0
    elapsed += clocks

  private var audioPosition = 0
  private var audioLimit = 0
  private var fieldSamples = -1
  private var carrySamples = 0
  private def syncAudioPort(): Unit =
    // Port transfers can form an entire handshake within one CPU slice.
    // Include access clocks already charged for the current instruction.
    val time = cycleTime
    if !running then return
    // A bus access can land in the next field. Synchronize the ports
    // through that access, but split the mixed PCM at the field edge.
    if time > audioLimit && fieldSamples < 0 then
      audioTo(audioLimit)
      fieldSamples = apu.dsp.samples
    audioTo(time)

  private def audioTo(end: Int): Unit =
    if end <= audioPosition then return
    audioClock += (end-audioPosition).toLong * 1024000
    audioPosition = end
    val quota = (audioClock / clock).toInt
    audioClock %= clock
    val start = apu.dsp.samples
    if cart.gb.isEmpty then apu.run(quota)
    else
      val sgb = expansion.asInstanceOf[SuperGameBoy]
      sgb.audio(quota)
      var sample = start
      while sample < apu.dsp.samples do
        sgb.gb.sound.mix(apu.dsp.pcm,sample*4)
        sample += 1
    if receiver != null then receiver.mix(apu.dsp,start)


  private var sliceStart = 0
  private def slice(end: Int): Unit =
    while sliceStart < end do
      val next = math.min(end,sliceStart+96)
      runTo(next)
      sliceStart = next

  def frame(render: Boolean = true): Unit =
    // A skipped field is still half of the next interlaced picture.
    video = render || ppu.interlacedTiming
    running = true
    line = 0
    val dsp = apu.dsp
    if carrySamples > 0 then
      System.arraycopy(dsp.pcm,fieldSamples*4,dsp.pcm,0,carrySamples*4)
    dsp.samples = carrySamples
    fieldSamples = -1
    carrySamples = 0
    if cart.gb.nonEmpty then expansion.asInstanceOf[SuperGameBoy].present(ppu)
    ppu.beginFrame()
    hdma = 255 // a disabled channel can still be enabled during the field
    java.util.Arrays.fill(transfer,false)
    val interlace = ppu.interlacedTiming
    val fieldLines = if interlace && !ppu.oddField then lines+1 else lines
    val short = !cart.pal && !interlace && ppu.oddField
    val long = cart.pal && interlace && ppu.oddField
    fieldClocks = 1364*fieldLines + (if short then -4 else if long then 4 else 0)
    frameLines = fieldLines
    events.begin(fieldClocks,ppu.height+1,short,long)
    joy.setVblank(0,ppu.height+1,fieldPhase)
    audioLimit = fieldClocks
    lineStart = 0
    while line < fieldLines do
      shortLine = short && line == 240
      val length = if shortLine then 1360 else if long && line == 311 then 1368 else 1364
      sliceStart = 0
      lineLength = length
      pendingH = false
      rendered = false
      setupH = line == 0
      // HDMA runs on line zero and every displayed line, including
      // the HBlank immediately before the first vblank scanline.
      hRequest = if setupH then 12+dmaPhase(0) else if line <= ppu.height then 1104 else Int.MaxValue
      refreshAt = 538-((fieldPhase+lineStart)&7)
      if elapsed >= refreshAt then
        dramRefresh(false)
      val light = if line <= ppu.height then ports(1).beam(line) else -1
      def detect(): Unit =
        slice(light*4)
        if io(0x201) >= 128 then ppu.latch(light,line)
      if light >= 0 && light*4 < 1096 then detect()
      slice(1096)
      if light*4 >= 1096 then detect()
      slice(length)
      finishLine()
      ppu.endLine(line)
      if hRequest != Int.MaxValue then
        dmaOffset = 0
        horizontal(false)
      events.advance(lineStart+length)
      elapsed -= length
      // A port access in the last instruction may fall on the next line.
      // Keep that partial line, just as we keep the CPU's clock debt.
      audioPosition -= length
      audioLimit -= length
      lineStart += length
      joy.advance(lineStart)
      line += 1
    if fieldSamples >= 0 then
      carrySamples = dsp.samples-fieldSamples
      dsp.samples = fieldSamples
    fieldPhase = (fieldPhase+fieldClocks)&255
    running = false

  io(0x201) = 255
  io(0x202) = 255
  put(0x204,65535)
  put(0x207,511)
  put(0x209,511)
  cpu.reset()
  // First opcode fetch at master clock 186. reset() already read the
  // two vector bytes, whose wait clocks have been charged by tick().
  elapsed = 186-waitClocks
  busCycles = 0
