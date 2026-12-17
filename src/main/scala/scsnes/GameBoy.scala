package scsnes

private[scsnes] final class GameBoy(media: GbMedia,val link: Icd2, report: Int => Unit = _ => ()) extends GbBus:
  val cpu = new Sm83(this)
  val mem = new Array[Int](65536)
  private val mapper = new GbMapper(media)
  private val lcd = new GbLcd(mem,link)
  private var bootstrap = media.boot.orNull
  val sound = new GbSound(bootstrap != null)
  private var divider, serial, dma = 0
  private var delay, source, dmaData, bus = 0
  private def segment(a: Int) = if a >= 0x8000 && a < 0xa000 then 2 else 1
  private var previousJoy = 15
  private var overflow, reload = false
  private val timerMask = Array(512,8,32,128)
  var clocks = 0L
  mem(0xff46) = 255
  if bootstrap != null then
    java.util.Arrays.fill(cpu.r,0)
    cpu.pc = 0
    cpu.sp = 0
    lcd.write(0xff40,0)
  else
    if media.second then cpu.r(7) = 255
    mem(0xff0f) = 1
    mem(0xff47) = 0xfc
    mem(0xff48) = 255
    mem(0xff49) = 255
    lcd.write(0xff40,0x91)

  // Interrupt arbitration looks into the upcoming fetch cycle. A TIMA
  // reload scheduled for that cycle will have asserted IF by the sample.
  def pending = (mem(0xff0f) | (if overflow then 4 else 0)) & mem(0xffff) & 31
  def acknowledge(mask: Int): Unit = mem(0xff0f) &= ~mask
  private def signal = (mem(0xff07) & 4) != 0 && (divider & timerMask(mem(0xff07) & 3)) != 0
  private def increment(): Unit =
    mem(0xff05) = (mem(0xff05)+1) & 255
    overflow = mem(0xff05) == 0
  private def joyEdge(): Unit =
    val current = link.buttons & 15
    if (previousJoy & ~current) != 0 then
      mem(0xff0f) |= 16
      cpu.wake()
    previousJoy = current
  def cycle(): Unit =
    clocks += 4
    reload = overflow
    if reload then
      overflow = false
      mem(0xff05) = mem(0xff06)
      mem(0xff0f) |= 4
    val high = signal
    divider = (divider+4) & 65535
    sound.cycle()
    if (divider & 8191) == 0 then sound.sequence()
    if high && !signal then increment()
    if serial > 0 then
      serial -= 1
      if serial == 0 then
        report(mem(0xff01))
        mem(0xff01) = 255
        mem(0xff02) &= 1
        mem(0xff0f) |= 8
    // FF46 latches immediately, but a restarted DMA keeps its previous
    // source for one more M-cycle. The transfer occupies cycles 2..161.
    bus = 0
    if delay > 0 then
      delay -= 1
      if delay == 0 then
        val page = mem(0xff46)
        source = (if page >= 224 then page-32 else page) << 8
        dma = 160
    if dma > 0 then
      val i = 160-dma
      bus = segment(source)
      dmaData = load(source+i)
      mem(0xfe00+i) = dmaData
      dma -= 1
    joyEdge()
    lcd.cycle()

  private def load(a: Int): Int =
    if a < 256 && bootstrap != null then bootstrap(a) & 255
    else if a < 0x8000 || (a >= 0xa000 && a < 0xc000) then mapper.read(a)
    else if a >= 0xe000 && a < 0xfe00 then mem(a-8192)
    else mem(a)
  def read(a: Int): Int =
    if bus != 0 && a >= 0xfe00 && a < 0xff00 then 255
    else if bus != 0 && a < 0xfe00 && segment(a) == bus then dmaData
    else if a >= 0x8000 && a < 0xa000 && !lcd.vramFree then 255
    else if a < 0xfe00 then load(a)
    else if a < 0xfea0 then if lcd.oamFree then mem(a) else 255
    else if a >= 0xff80 then mem(a)
    else a match
      case 0xff00 => link.buttons
      case 0xff01 | 0xff05 | 0xff06 => mem(a)
      case 0xff02 => mem(a) | 0x7e
      case 0xff04 => divider >> 8
      case 0xff07 => mem(a) | 0xf8
      case 0xff0f => mem(a) | 0xe0
      case _ if a >= 0xff10 && a < 0xff40 => sound.read(a-0xff10)
      case _ if a >= 0xff40 && a <= 0xff4b => mem(a)
      case _ => 255
  def write(a: Int,v: Int): Unit =
    if bus != 0 && a < 0xff00 && (a >= 0xfe00 || segment(a) == bus) then return
    if a < 0x8000 || (a >= 0xa000 && a < 0xc000) then mapper.write(a,v)
    else if a < 0xa000 then
      if lcd.vramWritable then mem(a) = v
    else if a < 0xe000 || a >= 0xff80 then mem(a) = v
    else if a < 0xfe00 then mem(a-8192) = v
    else if a < 0xfea0 then
      if lcd.oamWritable then mem(a) = v
    else a match
      case 0xff00 => link.joy(v); joyEdge()
      case 0xff01 | 0xff0f => mem(a) = v
      case 0xff02 =>
        mem(a) = v
        serial = if (v & 129) == 129 then 1024 else 0
      case 0xff04 | 0xff07 =>
        val high = signal
        if a == 0xff04 then
          if (divider & 4096) != 0 then sound.sequence()
          divider = 0
        else mem(a) = v
        if high && !signal then increment()
      case 0xff05 =>
        if !reload then
          mem(a) = v
          overflow = false
      case 0xff06 =>
        mem(a) = v
        if reload then mem(0xff05) = v
      case _ if a >= 0xff10 && a < 0xff40 => sound.write(a-0xff10,v)
      case 0xff40 | 0xff41 | 0xff45 => lcd.write(a,v)
      case 0xff44 => ()
      case 0xff46 => mem(a) = v; delay = 2
      case 0xff50 => if (v & 1) != 0 then bootstrap = null
      case _ if a >= 0xff42 && a <= 0xff4b => mem(a) = v
      case _ => ()
