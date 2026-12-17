package scsnes

/** DSP-2 bitmap commands. Packed pixels are sent left to right, high nibble first. */
final class Dsp2(cart: Cartridge) extends Expansion:
  def irq = false
  def run(clocks: Int): Unit = ()
  private val args = new Array[Int](512)
  private val out = new Array[Int](256)
  private var op, color, count, required, cursor, size = 0

  private def selected(a: Int): Boolean =
    (a & 0x600000) == 0x200000 && ((a & 0xf000) == 0x6000 || (a & 0xc000) == 0x8000)

  def readHost(addr: Int,dma: Boolean): Int =
    if !selected(addr) then -1
    else if cursor == size then 0xff
    else
      cursor += 1
      out(cursor-1)

  def writeHost(addr: Int,v: Int): Unit =
    if !selected(addr) then
      val index = cart.ramIndex(addr >> 16,addr & 65535)
      if index >= 0 then cart.ram(index) = v.toByte
    else if required == 0 then
      cursor = 0
      size = 0
      count = 0
      op = v & 15
      required = op match
        case 1 => 32
        case 3 | 5 | 6 => 1
        case 9 => 4
        case 13 => 2
        case _ => 0
    else
      args(count) = v
      count += 1
      if count == 1 then
        if op == 5 then required += v*2
        if op == 6 then required += v
      if count == 2 && op == 13 then required += (args(0)+1)/2
      if count == required then
        execute()
        required = 0

  private def pixel(start: Int,i: Int): Int =
    (args(start+i/2) >> (if (i & 1) == 0 then 4 else 0)) & 15

  private def pack(n: Int)(f: Int => Int): Unit =
    size = n
    for i <- 0 until n do out(i) = (f(2*i) << 4) | f(2*i+1)

  private def execute(): Unit = op match
    case 1 =>
      size = 32
      for row <- 0 until 8; plane <- 0 until 4 do
        var bits = 0
        for x <- 0 until 8 do bits = bits*2 + ((pixel(0,row*8+x) >> plane) & 1)
        out((plane/2)*16 + row*2 + (plane & 1)) = bits
    case 3 => color = args(0) & 15
    case 5 =>
      pack(args(0)) { i =>
        val foreground = pixel(1+args(0),i)
        if foreground == color then pixel(1,i) else foreground
      }
    case 6 => pack(args(0))(i => pixel(1,2*args(0)-1-i))
    case 9 =>
      val product = (args(0)+256*args(1))*(args(2)+256*args(3))
      size = 4
      for i <- 0 until 4 do out(i) = (product >>> (8*i)) & 255
    case 13 if args(0) > 0 =>
      val width = args(0)
      val dest = args(1)
      // The input length counts pixels, the output length counts packed bytes.
      // Approximate the scaler with a nearest-neighbour sample for each output.
      pack(dest)(i => pixel(2,i*width/(2*dest)))
    case _ => ()
