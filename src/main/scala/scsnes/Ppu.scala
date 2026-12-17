package scsnes

/** Scanline compositor. VRAM addresses are in words; colors stay BGR555
  * until after window clipping, subscreen math and brightness. */
final class Ppu(pal: Boolean):
  val vram = new Array[Int](32768)
  val palette = new Array[Int](256)
  val oam = new Array[Int](544)
  val r = new Array[Int](64)
  r(0) = 128
  val pixels = Array.fill(512*478)(0xff000000)
  private var vm, buffer, cg, cgLow, oamLow, oa, original, scrollLatch, m7Latch, fixed = 0
  private var h, v, status = 0
  private var field = 1 // beginFrame toggles into field zero on power-up
  private var hHigh, vHigh, latched = false
  private val sx, sy = new Array[Int](4)
  private val matrix = new Array[Int](8)
  private def mode = r(5) & 7
  def height: Int = if (r(51) & 4) != 0 then 239 else 224
  private def hires = mode == 5 || mode == 6
  private def lineWidth: Int = if hires || (r(51) & 8) != 0 then 512 else 256
  // HDMA can change BGMODE and SETINI between scanlines. Keep presentation
  // dimensions independent of the registers left by the vblank handler.
  private var wideFrame = false
  def width: Int = if wideFrame then 512 else 256
  def interlacedTiming: Boolean = (r(51) & 1) != 0
  def oddField: Boolean = field != 0
  def interlace: Boolean = hires && interlacedTiming
  def rows: Int = if interlace then 2*height else height
  def beginFrame(): Unit =
    wideFrame = false
    status = 0
    field ^= 1
  def vblank(): Unit = if (r(0) & 128) == 0 then oa = original
  def latch(x: Int,y: Int): Unit =
    h = x; v = y; latched = true
  private def vindex: Int =
    val n = (r(21) >> 2) & 3
    if n == 0 then vm & 32767
    else
      val mask = (1 << (7+n))-1
      (vm & (32767 ^ mask)) | ((vm << 3) & mask) | ((vm >> (4+n)) & 7)
  private def vramAvailable(y: Int) = (r(0) & 128) != 0 || y > height
  private def prefetch(y: Int): Unit =
    buffer = if vramAvailable(y) then vram(vindex) else 0
  private def advance(high: Boolean, reading: Boolean, y: Int): Unit =
    if high == ((r(21) & 128) != 0) then
      if reading then prefetch(y)
      vm = (vm + ((r(21) & 3) match
        case 0 => 1
        case 1 => 32
        case _ => 128)) & 65535
  private def oIndex = if oa < 512 then oa else 512 | (oa & 31)
  // Each PPU holds its own last read. Bits left undriven by a port
  // see that chip's data bus, independent of intervening CPU accesses.
  private var bus1, bus2 = 0
  def read(reg: Int, x: Int, y: Int, open: Int, latchEnabled: Boolean = true): Int =
    val data = readPort(reg,x,y,open,latchEnabled)
    reg match
      case 52 | 53 | 54 | 56 | 57 | 58 | 62 => bus1 = data
      case 59 | 60 | 61 | 63 => bus2 = data
      case _ => ()
    data
  private def readPort(reg: Int,x: Int,y: Int,open: Int,latchEnabled: Boolean): Int = reg match
    case 4 | 5 | 6 | 8 | 9 | 10 | 20 | 21 | 22 | 24 | 25 | 26 |
         36 | 37 | 38 | 40 | 41 | 42 => bus1
    case 52 | 53 | 54 => ((matrix(2)*r(28).toByte) >> (8*(reg-52))) & 255
    case 55 => latch(x,y); open
    case 56 =>
      val b = oam(oIndex)
      oa = (oa+1) & 1023
      b
    case 57 | 58 =>
      val data = buffer
      advance(reg == 58,true,y)
      if reg == 57 then data & 255 else data >> 8
    case 59 =>
      val b = palette(cg >> 1)
      cg = (cg+1) & 511
      if (cg & 1) == 1 then b & 255 else (b >> 8) | (bus2 & 128)
    case 60 => hHigh = !hHigh; if hHigh then h & 255 else (h >> 8) | (bus2 & 254)
    case 61 => vHigh = !vHigh; if vHigh then v & 255 else (v >> 8) | (bus2 & 254)
    case 62 => status | (bus1 & 16) | 1
    case 63 =>
      val result = (field << 7) | (bus2 & 32) | (if latched || !latchEnabled then 64 else 0) | (if pal then 16 else 0) | 3
      hHigh = false; vHigh = false
      if latchEnabled then latched = false
      result
    case _ => open

  def write(reg: Int, data: Int, y: Int = 0): Unit =
    r(reg) = data
    reg match
      case 2 | 3 =>
        original = ((r(3) & 1) << 9) | (r(2) << 1)
        oa = original
      case 4 =>
        if (oa & 1) == 0 then oamLow = data
        if oa >= 512 then oam(oIndex) = data
        else if (oa & 1) != 0 then
          oam(oa-1) = oamLow
          oam(oa) = data
        oa = (oa+1) & 1023
      case n if n >= 13 && n <= 20 =>
        val bg = (n-13)/2
        if (n & 1) == 1 then sx(bg) = (data << 8) | (scrollLatch & 248) | ((sx(bg) >> 8) & 7)
        else sy(bg) = (data << 8) | scrollLatch
        scrollLatch = data
        if n < 15 then
          matrix(n-13) = (data << 8) | m7Latch
          m7Latch = data
      case 22 | 23 =>
        vm = if reg == 22 then (vm & 0xff00) | data else (vm & 255) | (data << 8)
        prefetch(y)
      case 24 | 25 =>
        // The port still steps its word address when rendering owns VRAM.
        if vramAvailable(y) then
          val at = vindex
          vram(at) = if reg == 24 then (vram(at) & 0xff00) | data else (vram(at) & 255) | (data << 8)
        advance(reg == 25,false,y)
      case n if n >= 27 && n <= 32 =>
        matrix(n-25) = ((data << 8) | m7Latch).toShort.toInt
        m7Latch = data
      case 33 => cg = data << 1
      case 34 =>
        if (cg & 1) == 0 then cgLow = data else palette(cg >> 1) = cgLow | ((data & 127) << 8)
        cg = (cg+1) & 511
      case 50 =>
        val c = data & 31
        if (data & 32) != 0 then fixed = (fixed & ~31) | c
        if (data & 64) != 0 then fixed = (fixed & ~992) | (c << 5)
        if (data & 128) != 0 then fixed = (fixed & 1023) | (c << 10)
      case _ => ()

  private val depths = Array(Array(2,2,2,2),Array(4,4,2,0),Array(4,4,0,0),Array(8,4,0,0),
    Array(8,2,0,0),Array(4,2,0,0),Array(4,0,0,0),Array(8,7,0,0))
  // Low/high priority per BG, then four OBJ priorities.
  private val normal = Array(8,11,7,10,2,5,1,4,3,6,9,12)
  private val two = Array(3,7,1,5,0,0,0,0,2,4,6,8)
  private val affine = Array(3,3,1,5,0,0,0,0,2,4,6,8)
  private val single = Array(2,5,0,0,0,0,0,0,1,3,4,6)
  private val objSizes = Array(8,16,8,32,8,64,16,32,16,64,32,64,16,32,16,32)
  private val main, sub = new Array[Int](512)
  private val obj = new Array[Int](256)
  private def window(layer: Int,x: Int): Boolean =
    val settings = (r(35+(layer >> 1)) >> (4*(layer & 1))) & 15
    val w1 = (x >= r(38) && x <= r(39)) != ((settings & 1) != 0)
    val w2 = (x >= r(40) && x <= r(41)) != ((settings & 4) != 0)
    (settings & 10) match
      case 2 => w1
      case 8 => w2
      case 10 => ((r(42+(layer >> 2)) >> (2*(layer & 3))) & 3) match
        case 0 => w1 || w2
        case 1 => w1 && w2
        case 2 => w1 != w2
        case 3 => w1 == w2
      case _ => false
  private def plot(layer: Int,x: Int,px: Int): Unit =
    val bit = 1 << layer
    val masked = ((r(46) | r(47)) & bit) != 0 && window(layer,if lineWidth == 512 then x >> 1 else x)
    if (r(44) & bit) != 0 && px > main(x) && (!masked || (r(46) & bit) == 0) then main(x) = px
    if (r(45) & bit) != 0 && px > sub(x) && (!masked || (r(47) & bit) == 0) then sub(x) = px

  private def planes(addr: Int, depth: Int, bit: Int): Int =
    var shift = 0
    var result = 0
    while shift < depth do
      val pair = vram((addr+shift*4) & 32767) >> bit
      result |= ((pair & 1) | ((pair >> 7) & 2)) << shift
      shift += 2
    result
  private def tilemap(bg: Int,tx: Int,ty: Int): Int =
    val cfg = r(7+bg)
    var page = if (cfg & 1) != 0 then (tx >> 5) & 1 else 0
    if (cfg & 2) != 0 && (ty & 32) != 0 then page += 1+(cfg & 1)
    vram((((cfg & 252) << 8) + (page << 10) + ((ty & 31) << 5) + (tx & 31)) & 32767)
  private def direct(c: Int,p: Int) =
    ((c & 7) << 2) | ((c & 56) << 4) | ((c & 192) << 7) |
      ((p & 1) << 1) | ((p & 2) << 5) | ((p & 4) << 10)

  private def background(bg: Int,line: Int,depth: Int,priority: Array[Int]): Unit =
    val high = hires
    val big = (r(5) & (16 << bg)) != 0
    val tw = if big || high then 4 else 3
    val th = if big then 4 else 3
    val base = ((r(11+bg/2) >> (4*(bg & 1))) & 15) << 12
    val mosaic = if (r(6) & (1 << bg)) == 0 then 1 else 1+(r(6) >> 4)
    val y = (line - line%mosaic) * (if interlace then 2 else 1) + (if interlace then field else 0) + 1
    val stride = if lineWidth == 512 && !high then 2 else 1
    val off = mode == 2 || mode == 4 || mode == 6
    val scale = if high then 2 else 1
    val hori = sx(bg) * scale
    val fine = sx(bg) & 7
    val offsetShift = if (r(5) & 64) != 0 then 4 else 3
    var x = 0
    while x < lineWidth do
      val col = x/stride
      val screenX = col-col%mosaic
      var px = screenX+hori
      var py = y+sy(bg)
      if off && screenX + fine*scale >= 8*scale then
        // OPT columns are in 256-dot coordinates, even in mode 6.
        val ox = ((sx(2) & ~7) + screenX/scale + fine - 8) >> offsetShift
        val hv = tilemap(2,ox,sy(2) >> offsetShift)
        val mask = 0x2000 << bg
        if (hv & mask) != 0 then
          if mode == 4 && (hv & 32768) != 0 then py = y+hv
          else px = screenX + (fine + (hv & 0x3f8))*scale
        if mode != 4 then
          val vv = tilemap(2,ox,(sy(2)+8) >> offsetShift)
          if (vv & mask) != 0 then py = y+vv
      val tile = tilemap(bg,px >> tw,py >> th)
      if (tile & 0x4000) != 0 then px = ~px
      if (tile & 0x8000) != 0 then py = ~py
      val t = (tile + (if tw == 4 then (px >> 3) & 1 else 0) + (if big then (py & 8)*2 else 0)) & 1023
      val c = planes(base + t*depth*4 + (py & 7),depth,7-(px & 7))
      if c != 0 then
        val p = (tile >> 10) & 7
        val color = if depth == 8 then (if (r(48) & 1) != 0 then direct(c,p) else palette(c))
                    else palette((if mode == 0 then bg*32 else 0) + (p << depth) + c)
        val hi = (tile >> 13) & 1
        val rank = if bg == 2 && (r(5) & 15) == 9 && hi == 1 then 13 else priority(bg*2+hi)
        val pixel = (rank << 20) | (bg << 16) | color
        plot(bg,x,pixel)
        if stride == 2 then plot(bg,x+1,pixel)
      x += stride

  private def mode7(line: Int,priority: Array[Int]): Unit =
    def signed(n: Int) = (n << 19) >> 19
    def clip(n: Int) = if (n & 8192) != 0 then n | ~1023 else n & 1023
    val cx = signed(matrix(6))
    val cy = signed(matrix(7))
    val dx = clip(signed(matrix(0))-cx)
    val dy = clip(signed(matrix(1))-cy)
    val size = if (r(6) & 1) != 0 then (r(6) >> 4)+1 else 1
    val row = line - (line-1)%size
    val sy7 = if (r(26) & 2) != 0 then 255-row else row
    def origin(i: Int,c: Int) =
      (matrix(i)*dx & ~63) + (matrix(i+1)*dy & ~63) + (matrix(i+1)*sy7 & ~63) + (c << 8)
    val u = origin(2,cx)
    val v = origin(4,cy)
    var x = 0
    while x < lineWidth do
      val col = if lineWidth == 512 then x/2 else x
      val mx = col-col%size
      val xx = if (r(26) & 1) != 0 then 255-mx else mx
      val px = (u + matrix(2)*xx) >> 8
      val py = (v + matrix(4)*xx) >> 8
      val outside = ((px | py) & ~1023) != 0 && (r(26) & 128) != 0
      if !outside || (r(26) & 64) != 0 then
        val tile = if outside then 0 else vram(((py & 1016) << 4) | ((px >> 3) & 127)) & 255
        val c = vram((tile << 6) | ((py & 7) << 3) | (px & 7)) >> 8
        if c != 0 then plot(0,x,(priority(0) << 20) | (if (r(48) & 1) != 0 then direct(c,0) else palette(c)))
        if (r(51) & 64) != 0 && (c & 127) != 0 then
          plot(1,x,(priority(2+(c >> 7)) << 20) | 65536 | palette(c & 127))
      x += 1

  private val visible = new Array[Int](32)
  // OAM evaluation runs forward, tile fetch runs backwards. These limits
  // affect different ends of the OAM list, including invisible X = -256.
  private def sprites(line: Int,priority: Array[Int],render: Boolean): Unit =
    if render then java.util.Arrays.fill(obj,0)
    val first = if (r(3) & 128) == 0 then 0 else original >> 2
    val size = r(1) >> 5
    val interlaced = (r(51) & 2) != 0
    var count, tiles, i = 0
    while i < 128 && count < 33 do
      val n = (first+i) & 127
      val high = oam(512+n/4) >> (2*(n & 3))
      val left = oam(n*4) - ((high & 1) << 8)
      val large = (high & 2) >> 1
      val w = objSizes(2*size+large)
      val h = if size == 6 && large == 1 then 64 else if size >= 6 && large == 0 then 32 else w
      val dy = (line-oam(n*4+1)) & 255
      if dy < (if interlaced then h/2 else h) && (left == -256 || left+w > 0) then
        if count < 32 then visible(count) = n else status |= 64
        count += 1
      i += 1
    i = math.min(count,32)-1
    while i >= 0 && tiles <= 34 do
      val n = visible(i)
      val high = oam(512+n/4) >> (2*(n & 3))
      val left = oam(n*4) - ((high & 1) << 8)
      val w = objSizes(2*size+((high & 2) >> 1))
      val attr = oam(n*4+3)
      val base = ((r(1) & 7) << 13) + (if (attr & 1) == 0 then 0 else (((r(1) >> 3) & 3)+1)*4096)
      val pal = 128 + ((attr & 14) << 3)
      val rank = priority(8+((attr >> 4) & 3))
      var y = (line-oam(n*4+1)) & 255
      if interlaced then y = y*2+field
      if (attr & 128) != 0 then y ^= w-1
      val tile = (oam(n*4+2) + ((y >> 3) << 4)) & 255
      var start = left
      while start < left+w && start < 256 && tiles <= 34 do
        if start > -8 || left == -256 then
          tiles += 1
          if tiles > 34 then status |= 128
          else if render && left != -256 then
            var x = math.max(0,start)
            while x < math.min(start+8,256) do
              val dx = if (attr & 64) != 0 then w-1-(x-left) else x-left
              val t = (tile & 240) | ((tile+(dx >> 3)) & 15)
              val c = planes(base+t*16+(y & 7),4,7-(dx & 7))
              if c != 0 then obj(x) = (rank << 20) | (if pal < 192 then 6 << 16 else 4 << 16) | palette(pal+c)
              x += 1
        start += 8
      i -= 1
    if render then
      var x = 0
      while x < lineWidth do
        val px = obj(if lineWidth == 512 then x/2 else x)
        if px != 0 then plot(4,x,px)
        x += 1

  private def mask(rule: Int,inside: Boolean) = rule == 3 || rule == (if inside then 2 else 1)
  private def combine(x: Int): Int =
    if lineWidth == 512 && (x & 1) == 0 then return sub(x) & 32767
    val a = main(x)
    val b = sub(x)
    val inside = (r(48) & 240) != 0 && window(5,if lineWidth == 512 then x >> 1 else x)
    val clip = mask(r(48) >> 6,inside)
    val color = if clip then 0 else a & 32767
    val op = r(49)
    val layer = (a >> 16) & 7
    if layer == 6 || (op & (1 << layer)) == 0 || mask((r(48) >> 4) & 3, inside) then color
    else
      val useSub = (r(48) & 2) != 0
      val backdrop = (b >> 20) == 0
      val rhs = if useSub && !backdrop then b else fixed
      val half = if (op & 64) != 0 && !clip && (!useSub || !backdrop) then 1 else 0
      def channel(shift: Int): Int =
        val l = (color >> shift) & 31
        val r = (rhs >> shift) & 31
        val c = if (op & 128) != 0 then l-r else l+r
        math.min(31,math.max(0,c >> half)) << shift
      channel(0) | channel(5) | channel(10)

  private def doubleLine(start: Int): Unit =
    var x = 255
    while x >= 0 do
      val c = pixels(start+x)
      pixels(start+2*x) = c
      pixels(start+2*x+1) = c
      x -= 1

  def draw(line: Int,render: Boolean = true): Unit =
    val start = 512*(if interlace then line*2+field else line)
    if render && !wideFrame && lineWidth == 512 then
      wideFrame = true
      var y = 0
      while y < line do
        doubleLine(512*y)
        y += 1
    if (r(0) & 128) != 0 then
      if !render then return
      java.util.Arrays.fill(pixels,start,start+512,0xff000000)
      return
    val priority = mode match
      case 0 | 1 => normal
      case 6 => single
      case 7 => if (r(51) & 64) != 0 then affine else single
      case _ => two
    val drawObj = render && ((r(44) | r(45)) & 16) != 0
    if !drawObj then sprites(line,priority,false)
    if !render then return
    java.util.Arrays.fill(main, (5 << 16) | palette(0))
    java.util.Arrays.fill(sub, (5 << 16) | palette(0))
    val enabled = r(44) | r(45)
    if mode == 7 then mode7(line+1,priority)
    else
      var bg = 0
      while bg < 4 do
        val depth = depths(mode)(bg)
        if depth > 0 && (enabled & (1 << bg)) != 0 then background(bg,line,depth,priority)
        bg += 1
    if drawObj then sprites(line,priority,true)
    val colors = Ppu.colors(r(0) & 15)
    var x = 0
    while x < lineWidth do
      pixels(start+x) = colors(combine(x))
      x += 1
    if wideFrame && lineWidth == 256 then doubleLine(start)

object Ppu:
  // Dots 323 and 327 occupy six clocks except on the short NTSC line.
  private[scsnes] def dot(clock: Int,shortLine: Boolean): Int =
    if shortLine || clock < 1296 then clock >> 2
    else if clock < 1314 then (clock-2) >> 2
    else (clock-4) >> 2

  private val colors = Array.tabulate(16,32768) { (brightness, c) =>
    def level(shift: Int) = (((c >> shift) & 31)*brightness*255+232)/465
    0xff000000 | (level(0) << 16) | (level(5) << 8) | level(10)
  }
