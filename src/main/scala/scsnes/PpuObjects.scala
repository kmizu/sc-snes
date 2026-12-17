package scsnes

/** During V=y the PPU displays the previous buffer and prepares row y.
  * A line is advanced lazily at port accesses, even on skipped frames. */
private[scsnes] final class PpuObjects(r: Array[Int],oam: Array[Int],vram: Array[Int]):
  private val widths = Array(8,16,8,32,8,64,16,32,16,64,32,64,16,32,16,32)
  private val selected = new Array[Int](32)
  private val rows = Array.ofDim[Int](2,256)
  private var y = -1
  private var first, index, count, latch, nextDot, tiles, col = 0
  private var left, width, attr, base, row, tile, start, addr, low = 0
  var status = 0

  def beginFrame(): Unit =
    status = 0
    y = -1

  def port(logical: Int): Int =
    if logical < 512 then (latch << 2) | (logical & 1) else 512 | (latch >> 2)

  def pixels(line: Int): Array[Int] = rows(line & 1)

  def begin(line: Int,oa: Int): Unit =
    y = line
    first = if (r(3) & 128) == 0 then 0 else oa >> 2
    index = 0
    count = 0
    tiles = 0
    col = 0
    width = 0
    nextDot = 270
    java.util.Arrays.fill(pixels(y),0)

  private def high(n: Int) = oam(512+(n >> 2)) >> (2*(n & 3))
  private def select(n: Int): Unit =
    val bits = high(n)
    val x = oam(4*n) - ((bits & 1) << 8)
    val size = r(1) >> 5
    val large = (bits >> 1) & 1
    val w = widths(2*size+large)
    val interlace = (r(51) >> 1) & 1
    // OBSEL 6/7 small objects lose their lower square in OBJ interlace
    // before the source rows are split between the two fields.
    val h = if size == 6 && large == 1 then 64
            else if size >= 6 && large == 0 && interlace == 0 then 32
            else w
    val dy = (y-oam(4*n+1)) & 255
    if dy < (h >> interlace) && (x == -256 || x+w > 0) then
      latch = n
      if count < 32 then selected(count) = n else status |= 64
      count += 1

  private def load(n: Int,field: Int): Unit =
    latch = n
    val bits = high(n)
    left = oam(4*n) - ((bits & 1) << 8)
    width = widths(2*(r(1) >> 5)+((bits >> 1) & 1))
    attr = oam(4*n+3)
    base = ((r(1) & 7) << 13) + (if (attr & 1) == 0 then 0 else (((r(1) >> 3) & 3)+1)*4096)
    row = (y-oam(4*n+1)) & 255
    if (r(51) & 2) != 0 then row = row*2+field
    if (attr & 128) != 0 then row ^= width-1
    tile = (oam(4*n+2) + ((row >> 3) << 4)) & 255
    col = if left == -256 then 0 else math.max(0,(-left) & ~7)

  // One eight-pixel sliver per two dots. X=-256 consumes slots even
  // though no pixels can reach the screen. Earlier OAM entries win.
  private def fetchLow(field: Int): Unit =
    while col >= width || left+col >= 256 do
      if count == 0 then
        nextDot = 341
        return
      count = math.min(count,32)-1
      if (r(0) & 128) != 0 then
        nextDot += 2
        return
      load(selected(count),field)
    if tiles >= 34 then
      status |= 128
      nextDot = 341
      return
    tiles += 1
    start = left+col
    val dx = if (attr & 64) != 0 then width-8-col else col
    val t = (tile & 240) | ((tile+(dx >> 3)) & 15)
    addr = (base+t*16+(row & 7)) & 32767
    low = if (r(0) & 128) == 0 then vram(addr) else 0
    col += 8
    nextDot += 1

  private def fetchHigh(): Unit =
    val upper = if (r(0) & 128) == 0 then vram(addr+8) else 0
    val out = pixels(y)
    val flags = ((attr & 48) << 4) | 128 | ((attr & 14) << 3)
    var x = math.max(0,start)
    while x < math.min(start+8,256) do
      val bit = if (attr & 64) != 0 then x-start else 7-(x-start)
      val a = low >> bit
      val b = upper >> bit
      val c = (a & 1) | ((a >> 7) & 2) | ((b << 2) & 4) | ((b >> 5) & 8)
      if c != 0 then out(x) = flags | c
      x += 1
    nextDot += 1

  def advance(line: Int,dot: Int,oa: Int,field: Int): Unit =
    if line < y then return
    if line != y then begin(line,oa)
    val limit = math.min(128,(dot+1) >> 1)
    if (r(0) & 128) == 0 then
      while index < limit && count <= 32 do
        select((first+index) & 127)
        index += 1
    index = limit
    while nextDot < dot do
      if (nextDot & 1) == 0 then fetchLow(field) else fetchHigh()
