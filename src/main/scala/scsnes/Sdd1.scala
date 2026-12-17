package scsnes

/** S-DD1 adaptive bitstream decoder. The DMA channel still controls the B-bus
  * pattern and byte count. Only the fixed source read changes during transfer. */
final class Sdd1(cart: Cartridge) extends Expansion:
  private val pages = Array(0,1,2,3)
  private var enable, requests, channel = 0
  private var stream: Decoder = null

  def irq = false
  def run(clocks: Int): Unit = ()
  private def physical(a: Int): Int =
    val page = pages((a >> 20) & 3)
    cart.linearRom(((page & 15) << 20) | (a & 0xfffff))
  private def register(a: Int) = (a & 0x40fff8) == 0x4800
  private def sram(a: Int) =
    if cart.ram.isEmpty then -1
    else if (a & 0x40e000) == 0x6000 || (a & 0xf80000) == 0x700000 then a & (cart.ram.length-1)
    else -1

  def readHost(addr: Int,dma: Boolean): Int =
    if addr >= 0xc00000 then
      if dma && stream != null then stream.next() else physical(addr)
    else if register(addr) then (addr & 7) match
      case 0 => enable
      case 1 => requests
      case i if i >= 4 => pages(i-4)
      case _ => -1
    else if (addr & 0x408000) == 0x8000 then
      val mirror = (pages(if addr >= 0x800000 then 3 else 1) & 128) != 0
      cart.linearRom(((addr >> 1) & (if mirror then 0xf8000 else 0x1f8000)) | (addr & 32767))
    else
      val off = sram(addr)
      if off >= 0 then cart.ram(off) & 255 else -1

  def writeHost(addr: Int,v: Int): Unit =
    if register(addr) then (addr & 7) match
      case 0 => enable = v
      case 1 => requests = v
      case i if i >= 4 => pages(i-4) = v & 0x8f
      case _ => ()
    else
      val off = sram(addr)
      if off >= 0 then cart.ram(off) = v.toByte

  override def startDma(index: Int,source: Int,control: Int): Unit =
    channel = 1 << index
    if (enable & requests & channel) != 0 && source >= 0xc00000 && (control & 0x88) == 8 then
      stream = new Decoder(source)
  override def finishDma(): Unit =
    if stream != null then requests &= ~channel
    stream = null

  private final class Decoder(start: Int):
    private val header = physical(start)
    private val format = header >>> 6
    private val historyMask = ((header >> 4) & 3) match
      case 0 => 0x1c0
      case 2 => 0xc0
      case _ => 0x180
    private val recent = if (header & 48) == 48 then 3 else 1
    private val history = new Array[Int](8)
    private val model, majority = new Array[Int](32)
    private val runs = new Array[Int](8)
    private val minority = new Array[Boolean](8)
    private var position, offset = 0
    private var bits = header & 15
    private var left = 4
    private def input(): Int =
      if left == 0 then
        position += 1
        bits = physical(start+position)
        left = 8
      left -= 1
      (bits >> left) & 1

    private def bit(plane: Int): Int =
      val old = history(plane)
      val ctx = ((plane & 1) << 4) | ((old & historyMask) >> 5) | (old & recent)
      val state = model(ctx)
      val order = Sdd1.order(state)
      if runs(order) == 0 then
        minority(order) = input() != 0
        var length = 1 << order
        if minority(order) then
          var j = 0
          while j < order do
            length -= input() << j
            j += 1
        runs(order) = length
      runs(order) -= 1
      var value = majority(ctx)
      if runs(order) == 0 then
        if minority(order) then
          value ^= 1
          if state < 2 then majority(ctx) = value
          model(ctx) = Sdd1.rare(state)
        else model(ctx) = if state == 0 then 25 else if state == 32 then 24 else if state == 24 then 24 else state+1
      history(plane) = (old << 1) | value
      value

    def next(): Int =
      if format == 3 then
        var value, i = 0
        while i < 8 do
          value |= bit(i) << i
          i += 1
        value
      else
        val pair = if format == 0 then 0 else (offset >> 3) & (if format == 1 then 6 else 2)
        if (offset & 1) == 0 then
          var i = 0
          while i < 8 do
            bit(pair); bit(pair+1)
            i += 1
        val value = history(pair+(offset & 1)) & 255
        offset += 1
        value

private object Sdd1:
  val order = Array(0,0,0,0,0,1,1,1,1,2,2,2,2,3,3,3,3,4,4,5,5,6,6,7,7,0,1,2,3,4,5,6,7)
  val rare = Array(25,1,1,2,3,4,5,6,7,8,9,10,11,12,13,14,15,16,17,18,19,20,21,22,23,1,2,4,8,12,16,18,22)
