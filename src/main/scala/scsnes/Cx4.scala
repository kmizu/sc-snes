package scsnes

/** Cartridge interface for Capcom's CX4. Code comes from the inserted
  * cartridge, including the per-game dispatch table and drawing routines. */
final class Cx4(cart: Cartridge) extends Expansion:
  private val core = new Hg51b
  private val io = new Array[Int](128)
  io(0x50) = 0x33
  io(0x52) = 1
  private val cache = Array.ofDim[Int](2,256)
  private val tag = Array(-1,-1)
  private var page, fill, dma, source, destination, sleep, delay = 0
  private var phase = 0L
  private var locked, interrupt = false
  def irq: Boolean = interrupt
  private def active = fill > 0 || dma > 0 || core.pending > 0
  private def running = active || !core.halted
  private def word(i: Int) = io(i) | (io(i+1) << 8)
  private def addr(i: Int) = word(i) | (io(i+2) << 16)
  private def rom(a: Int) = (a & 0x408000) == 0x8000 || (a & 0xc00000) == 0xc00000
  private def ram(a: Int) = (a & 0xf88000) == 0x700000
  private def local(a: Int) = (a & 0x40e000) == 0x6000
  private def codeBase(bank: Int) = (addr(0x49)+(bank << 9)) & 0xffffff
  private def readRom(a: Int) = cart.linearRom(((a >>> 1) & 0x1f8000) | (a & 0x7fff))

  private def readLocal(a: Int): Int =
    val i = a & 4095
    if i < 3072 then core.ram(i)
    else if i < 0xf40 then 0
    else if i >= 0xf80 then
      val b = i & 63
      if b < 48 then (core.gpr(b/3) >>> (8*(b%3))) & 255 else 0
    else if i == 0xf48 then page
    else if i >= 0xf53 && i < 0xf60 then
      (if active then 128 else 0) | (if running then 64 else 0) |
        (if interrupt then 2 else 0) | (if sleep != 0 then 1 else 0)
    else io(i & 127)

  def readHost(addr: Int,dma: Boolean): Int =
    if local(addr) then readLocal(addr)
    else if rom(addr) then
      if active && (addr & 0x7fffc0) == 0xffc0 then readLocal(0x7f40 | (addr & 63))
      else readRom(addr)
    else if ram(addr) then 0
    else -1

  private def busRead(a: Int): Int =
    if rom(a) then readRom(a)
    else if local(a) then readLocal(a)
    else 0

  private def cacheLoad(bank: Int): Unit =
    tag(page) = codeBase(bank)
    fill = 512

  private def stop(): Unit =
    core.halted = true
    if io(0x51) == 0 then interrupt = true

  private def ensurePage(): Unit =
    val target = codeBase(core.bank)
    if tag(page) != target then
      page ^= 1
      if tag(page) != target then
        if (io(0x4c) & (1 << page)) != 0 then page ^= 1
        if (io(0x4c) & (1 << page)) != 0 then stop()
        else cacheLoad(core.bank)

  def writeHost(address: Int,v: Int): Unit =
    if local(address) then
      val i = address & 4095
      if i < 3072 then core.ram(i) = v
      else if i >= 0xf80 then
        val b = i & 63
        if b < 48 then
          val s = 8*(b%3)
          core.gpr(b/3) = (core.gpr(b/3) & ~(255 << s)) | (v << s)
      else if i >= 0xf40 then
        val port = i & 127
        io(port) = v
        port match
          case 0x47 if core.halted =>
            source = addr(0x40)
            destination = addr(0x45)
            dma = word(0x43)
          case 0x48 =>
            page = v & 1
            if core.halted then cacheLoad(word(0x4d) & 0x7fff)
          case 0x4c => io(port) &= 3
          case 0x4e => io(port) &= 127
          case 0x4f if core.halted => core.start(word(0x4d),v)
          case 0x50 =>
            io(port) &= 0x77
            core.romWait = (v >>> 4) & 7
            core.ramWait = v & 7
          case 0x51 =>
            io(port) &= 1
            if io(port) != 0 then interrupt = false
          case 0x52 => io(port) &= 1
          case 0x53 =>
            core.halted = true
            locked = false
            dma = 0
            if fill > 0 then tag(page) = -1
            fill = 0
          case 0x55 => sleep = -1
          case p if p >= 0x56 && p <= 0x5c => sleep = (p-0x55)*32
          case 0x5d => sleep = 0
          case 0x5e => interrupt = false
          case _ => ()

  private def latency(a: Int): Int =
    if rom(a) then 1+core.romWait else if ram(a) then 1+core.ramWait else 0

  private def advanceTransfer(): Unit =
    if fill > 0 then
      val i = 512-fill
      val a = (tag(page)+i) & 0xffffff
      val value = busRead(a)
      if (i & 1) == 0 then cache(page)(i/2) = value
      else cache(page)(i/2) |= value << 8
      fill -= 1
      delay = math.max(0,latency(a)-1)
    else if (rom(source) && rom(destination)) || (ram(source) && ram(destination)) then
      locked = true
    else
      val value = busRead(source)
      val dest = destination
      delay = math.max(0,latency(source)+latency(dest)-1)
      source = (source+1) & 0xffffff
      destination = (destination+1) & 0xffffff
      dma -= 1
      writeHost(dest,value)

  private def clock(): Unit =
    if core.pending > 0 then
      core.pending -= 1
      if core.pending == 0 then
        if core.busWrite then writeHost(core.busAddress,core.busData & 255)
        else core.busData = busRead(core.busAddress)
    if locked || sleep < 0 then return
    if sleep > 0 then sleep -= 1
    else if delay > 0 then delay -= 1
    else if fill > 0 || dma > 0 then advanceTransfer()
    else if !core.halted then
      ensurePage()
      if fill == 0 && !core.halted then
        delay = core.execute(cache(page)(core.pc))-1
        if core.crossed then
          core.crossed = false
          if page == 1 || (io(0x4c) & 2) != 0 then core.halted = true
          page = 1
        if core.halted then stop()

  def run(clocks: Int): Unit =
    if !running && sleep == 0 && delay == 0 then return
    phase += clocks*20000000L
    val snes = if cart.pal then 21281370 else 21477272
    var ticks = (phase/snes).toInt
    phase %= snes
    while ticks > 0 && !locked && sleep >= 0 do
      clock()
      ticks -= 1
