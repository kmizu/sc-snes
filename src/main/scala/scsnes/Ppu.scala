package scsnes

/** Scanline compositor. VRAM addresses are in words; colors stay BGR555
  * until after window clipping, subscreen math and brightness. */
final class Ppu(pal: Boolean):
  val vram = new Array[Int](32768)
  val palette = new Array[Int](256)
  val oam = new Array[Int](544)
  val r = new Array[Int](64)
  r(0) = 128
  private val progressive = Array.fill(512*478)(0xff000000)
  private lazy val woven = Array.fill(512*478)(0xff000000)
  private var tallFrame, previousTall = false
  def pixels: Array[Int] = if tallFrame then woven else progressive
  private var vm, buffer, cg, cgLow, oamLow, oa, original, scrollLatch, m7Latch, fixed = 0
  private var h, v = 0
  private val objects = new PpuObjects(r,oam,vram)
  private var field = 1 // beginFrame toggles into field zero on power-up
  private var paletteBus = 0
  private var scanY = -1
  private var cursor = 0
  private var hHigh, vHigh, latched = false
  private val sx, sy = new Array[Int](4)
  // All BG layers share two latches. Vertical writes update only the
  // coarse byte latch, leaving the last horizontal fine bits intact.
  private var fineScrollLatch = 0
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
  // Only modes 5/6 select alternate BG source rows. All modes can
  // change palette, objects or tile data between interlaced fields.
  private def interlacedBackground: Boolean = hires && interlacedTiming
  private var renderedHeight = 0
  def rows: Int =
    val visible = if renderedHeight == 0 then height else renderedHeight
    if tallFrame then 2*visible else visible
  // Zero-based line at which the shared vertical mosaic counter reloads.
  private var mosaicStart = 0
  // Keep the sampled index (including transparency), not the final RGB.
  // Windows, CGRAM and color math still act on each emitted dot.
  private val heldPixel = new Array[Int](4)
  private val heldUntil = new Array[Int](4)
  private val affineX = new Array[Int](2)
  private val affineRemaining = new Array[Int](2)
  private def resetHorizontal(): Unit =
    java.util.Arrays.fill(heldUntil,0)
    java.util.Arrays.fill(affineX,0)
    java.util.Arrays.fill(affineRemaining,(r(6) >> 4)+1)

  private def mosaicRow(line: Int): Int =
    val size = (r(6) >> 4)+1
    if line < mosaicStart then mosaicStart-size else line-(line-mosaicStart)%size

  private var oamCheckLine = -1
  def beginFrame(): Unit =
    oamCheckLine = -1
    mosaicStart = 0
    wideFrame = false
    previousTall = tallFrame
    tallFrame = false
    renderedHeight = 0
    scanY = -1
    objects.beginFrame()
    field ^= 1
  // Anomie's SNES Timing Doc, OAM RESET. Process the edge before
  // accesses at H=10, including accesses that cross a CPU slice boundary.
  private def checkOamReload(y: Int,x: Int): Unit =
    if (y == 225 || y == 240) && x >= 10 && y > oamCheckLine then
      oamCheckLine = y
      if y == height+1 && (r(0) & 128) == 0 then oa = original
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
  private def oIndex(y: Int) =
    if (r(0) & 128) == 0 && y <= height then objects.port(oa)
    else if oa < 512 then oa else 512 | (oa & 31)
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
      val b = oam(oIndex(y))
      oa = (oa+1) & 1023
      b
    case 57 | 58 =>
      val data = buffer
      advance(reg == 58,true,y)
      if reg == 57 then data & 255 else data >> 8
    case 59 =>
      val b = palette(cgramAddress(x,y))
      cg = (cg+1) & 511
      if (cg & 1) == 1 then b & 255 else (b >> 8) | (bus2 & 128)
    case 60 => hHigh = !hHigh; if hHigh then h & 255 else (h >> 8) | (bus2 & 254)
    case 61 => vHigh = !vHigh; if vHigh then v & 255 else (v >> 8) | (bus2 & 254)
    case 62 => objects.status | (bus1 & 16) | 1
    case 63 =>
      val result = (field << 7) | (bus2 & 32) | (if latched || !latchEnabled then 64 else 0) | (if pal then 16 else 0) | 3
      hHigh = false; vHigh = false
      if latchEnabled then latched = false
      result
    case _ => open

  private def cgramAddress(x: Int,y: Int): Int =
    if (r(0) & 128) == 0 && y > 0 && y <= height && x >= 22 && x < 274 then paletteBus
    else cg >> 1

  def write(reg: Int, data: Int, y: Int = 0, x: Int = 0): Unit =
    if reg == 0 && (r(0) & 128) != 0 && y == height+1 then oa = original
    if reg == 5 && (data & 7) != mode then resetHorizontal()
    if reg == 6 && r(6) < 16 && data >= 16 && scanY == y then
      // Width one reloads every dot, even for a hidden layer.
      var bg = 0
      while bg < 4 do
        heldUntil(bg) = heldUntil(bg).max(cursor)
        bg += 1
    if reg == 6 && (data & 15) != 0 then
      if (r(6) & 15) == 0 || y == 0 then mosaicStart = y+(data >> 4)+1
      else if (r(6) >> 4) != (data >> 4) && y > mosaicStart then
        // Keep the remaining count until the next reload.
        mosaicStart = mosaicRow(y-1)+(r(6) >> 4)+1
    r(reg) = data
    reg match
      case 2 | 3 =>
        original = ((r(3) & 1) << 9) | (r(2) << 1)
        oa = original
      case 4 =>
        if (oa & 1) == 0 then oamLow = data
        if oa >= 512 then oam(oIndex(y)) = data
        else if (oa & 1) != 0 then
          val addr = oIndex(y)
          oam(addr-1) = oamLow
          oam(addr) = data
        oa = (oa+1) & 1023
      case n if n >= 13 && n <= 20 =>
        val bg = (n-13)/2
        if (n & 1) == 1 then
          sx(bg) = (data << 8) | (scrollLatch & 248) | fineScrollLatch
          fineScrollLatch = data & 7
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
        if (cg & 1) == 0 then cgLow = data else palette(cgramAddress(x,y)) = cgLow | ((data & 127) << 8)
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
  private val main, sub = new Array[Int](512)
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

  private def background(bg: Int,line: Int,depth: Int,priority: Array[Int],from: Int,end: Int): Unit =
    val high = hires
    val big = (r(5) & (16 << bg)) != 0
    val tw = if big || high then 4 else 3
    val th = if big then 4 else 3
    val base = ((r(11+bg/2) >> (4*(bg & 1))) & 15) << 12
    val grouped = (r(6) & (1 << bg)) != 0
    val size = (r(6) >> 4)+1
    val row = if grouped then mosaicRow(line) else line
    // Visible scanlines start at V=1. Double V before adding the field
    // bit, which is suppressed when mosaic shares a row across fields.
    val y = if interlacedBackground then (row+1)*2 + (if grouped then 0 else field) else row+1
    val stride = if lineWidth == 512 && !high then 2 else 1
    val off = mode == 2 || mode == 4 || mode == 6
    val scale = if high then 2 else 1
    val hori = sx(bg) * scale
    val fine = sx(bg) & 7
    val offsetYShift = if (r(5) & 64) != 0 then 4 else 3
    // In mode 6 both BG3 cell sizes span 16 hires pixels (8 dots).
    val offsetXShift = if high then 3 else offsetYShift
    def sampleTile(screenX: Int): Int =
      var px = screenX+hori
      var py = y+sy(bg)
      if off && screenX + fine*scale >= 8*scale then
        // OPT columns are in 256-dot coordinates, even in mode 6.
        val ox = ((sx(2) & ~7) + screenX/scale + fine - 8) >> offsetXShift
        val hv = tilemap(2,ox,sy(2) >> offsetYShift)
        val mask = 0x2000 << bg
        if (hv & mask) != 0 then
          if mode == 4 && (hv & 32768) != 0 then py = y+hv
          else px = screenX + (fine + (hv & 0x3f8))*scale
        if mode != 4 then
          val vv = tilemap(2,ox,(sy(2)+8) >> offsetYShift)
          if (vv & mask) != 0 then py = y+vv
      val tile = tilemap(bg,px >> tw,py >> th)
      if (tile & 0x4000) != 0 then px = ~px
      if (tile & 0x8000) != 0 then py = ~py
      val t = (tile + (if tw == 4 then (px >> 3) & 1 else 0) + (if big then (py & 8)*2 else 0)) & 1023
      val c = planes(base + t*depth*4 + (py & 7),depth,7-(px & 7))
      if c != 0 then
        val p = (tile >> 10) & 7
        val color = if depth == 8 then (if (r(48) & 1) != 0 then 0x8000 | direct(c,p) else c)
                    else (if mode == 0 then bg*32 else 0) + (p << depth) + c
        val hi = (tile >> 13) & 1
        val rank = if bg == 2 && (r(5) & 15) == 9 && hi == 1 then 13 else priority(bg*2+hi)
        (rank << 20) | (bg << 16) | color
      else 0

    var x = from
    while x < end do
      val col = x/stride
      val pixel =
        if size == 1 && (!high || !grouped) && heldUntil(bg) <= col/scale then sampleTile(col)
        else
          val dot = col/scale
          if dot >= heldUntil(bg) then
            // A skipped span can jump over several whole groups.
            val start = dot-(dot-heldUntil(bg))%size
            heldPixel(bg) = sampleTile(start*scale)
            heldUntil(bg) = start+size
          if grouped then heldPixel(bg) else sampleTile(col)
      if pixel != 0 then
        plot(bg,x,pixel)
        if stride == 2 then plot(bg,x+1,pixel)
      x += stride

  private def mode7(line: Int,priority: Array[Int],from: Int,end: Int): Unit =
    def signed(n: Int) = (n << 19) >> 19
    def clip(n: Int) = if (n & 8192) != 0 then n | ~1023 else n & 1023
    val cx = signed(matrix(6))
    val cy = signed(matrix(7))
    val dx = clip(signed(matrix(0))-cx)
    val dy = clip(signed(matrix(1))-cy)
    val size = (r(6) >> 4)+1
    val row = if (r(6) & 1) != 0 then mosaicRow(line-1)+1 else line
    val sy7 = if (r(26) & 2) != 0 then 255-row else row
    def origin(i: Int,c: Int) =
      (matrix(i)*dx & ~63) + (matrix(i+1)*dy & ~63) + (matrix(i+1)*sy7 & ~63) + (c << 8)
    val u = origin(2,cx)
    val v = origin(4,cy)
    def sample(mx: Int): Int =
      val xx = if (r(26) & 1) != 0 then 255-mx else mx
      val px = (u + matrix(2)*xx) >> 8
      val py = (v + matrix(4)*xx) >> 8
      val outside = ((px | py) & ~1023) != 0 && (r(26) & 128) != 0
      if !outside || (r(26) & 64) != 0 then
        val tile = if outside then 0 else vram(((py & 1016) << 4) | ((px >> 3) & 127)) & 255
        vram((tile << 6) | ((py & 7) << 3) | (px & 7)) >> 8
      else 0
    // Mode 7 holds an input coordinate, before flip and affine transform.
    // Disabled layers advance by one without consuming the mosaic counter.
    def coordinate(bg: Int): Int =
      val value = affineX(bg)
      if (r(6) & (1 << bg)) == 0 then affineX(bg) += 1
      else
        affineRemaining(bg) -= 1
        if affineRemaining(bg) == 0 then
          affineRemaining(bg) = size
          affineX(bg) += size
      value
    val stride = if lineWidth == 512 then 2 else 1
    var x = from
    while x < end do
      val mx = coordinate(0)
      val ex = coordinate(1)
      val c = sample(mx)
      if c != 0 then
        val pixel = (priority(0) << 20) | (if (r(48) & 1) != 0 then 0x8000 | direct(c,0) else c)
        plot(0,x,pixel)
        if stride == 2 then plot(0,x+1,pixel)
      if (r(51) & 64) != 0 then
        val e = if ex == mx then c else sample(ex)
        if (e & 127) != 0 then
          val pixel = (priority(2+(e >> 7)) << 20) | 65536 | (e & 127)
          plot(1,x,pixel)
          if stride == 2 then plot(1,x+1,pixel)
      x += stride

  private def sprites(line: Int,priority: Array[Int],from: Int,end: Int): Unit =
    val data = objects.pixels(line)
    val shift = if lineWidth == 512 then 1 else 0
    var x = from
    while x < end do
      val px = data(x >> shift)
      if px != 0 then
        val pal = px & 255
        val rank = priority(8+(px >> 8))
        plot(4,x,(rank << 20) | (if pal < 192 then 6 << 16 else 4 << 16) | pal)
      x += 1

  private def mask(rule: Int,inside: Boolean) = rule == 3 || rule == (if inside then 2 else 1)
  // Keep the palette index through priority selection. Only a winning
  // pixel drives the palette bus, and direct color bypasses CGRAM.
  private def resolve(pixel: Int): Int =
    if (pixel & 0x8000) != 0 then pixel & 32767
    else
      paletteBus = pixel & 255
      palette(paletteBus)
  // The even half-dot uses the previous main pixel's color math decisions.
  // Keep resolved colors across raster segments, including palette writes.
  private var priorColor, priorHalf = 0
  private var priorClip, priorMath, priorSub = false
  private def combine(x: Int): Int =
    if lineWidth == 512 && (x & 1) == 0 then
      val below = resolve(sub(x))
      val color = if priorClip then 0 else below
      return if priorMath then blend(color,if priorSub then priorColor else fixed,priorHalf) else color
    val a = main(x)
    val b = sub(if lineWidth == 512 then x-1 else x)
    val below = resolve(b)
    val above = resolve(a)
    val inside = (r(48) & 240) != 0 && window(5,if lineWidth == 512 then x >> 1 else x)
    val clip = mask(r(48) >> 6,inside)
    val color = if clip then 0 else above
    val op = r(49)
    val layer = (a >> 16) & 7
    priorColor = above
    priorClip = clip
    priorMath = layer != 6 && (op & (1 << layer)) != 0 && !mask((r(48) >> 4) & 3, inside)
    if !priorMath then color
    else
      val useSub = (r(48) & 2) != 0
      val backdrop = (b >> 20) == 0
      val rhs = if useSub && !backdrop then below else fixed
      val half = if (op & 64) != 0 && !clip && (!useSub || !backdrop) then 1 else 0
      priorSub = useSub && !backdrop
      priorHalf = half
      blend(color,rhs,half)

  private def blend(color: Int,rhs: Int,half: Int): Int =
    val op = r(49)
    def channel(shift: Int): Int =
      val l = (color >> shift) & 31
      val r = (rhs >> shift) & 31
      val c = if (op & 128) != 0 then l-r else l+r
      math.min(31,math.max(0,c >> half)) << shift
    channel(0) | channel(5) | channel(10)

  private def doubleLine(start: Int,count: Int): Unit =
    var x = count-1
    while x >= 0 do
      val c = pixels(start+x)
      pixels(start+2*x) = c
      pixels(start+2*x+1) = c
      x -= 1

  // Physical coordinates are always 256 dots wide. A high resolution
  // segment promotes every pixel emitted so far, including this line.
  private def span(line: Int,left: Int,right: Int,render: Boolean,fetch: Boolean): Unit =
    if render then
      // SETINI can expose only part of the overscan area. Start it
      // black, leaving skipped frames and the opposite parity intact.
      if renderedHeight == 0 then
        java.util.Arrays.fill(progressive,224*512,239*512,0xff000000)
        if previousTall then
          var row = 448+field
          while row < 478 do
            java.util.Arrays.fill(woven,row*512,(row+1)*512,0xff000000)
            row += 2
      renderedHeight = height
    val high = lineWidth == 512
    // Both parities share a 512-dot surface, even if only one uses hires.
    if render && !wideFrame && (high || interlacedTiming) then
      wideFrame = true
      var y = 0
      while y < line do
        doubleLine(512*y,256)
        y += 1
      doubleLine(512*line,left)
    // Once a field contains interlaced video, every subsequent segment
    // belongs to that same parity, even if HDMA switches back to low res.
    // Width promotion above has already expanded the prefix to 512 dots.
    if render && interlacedTiming && !tallFrame then
      if !previousTall then java.util.Arrays.fill(woven,0xff000000)
      var y = 0
      while y < line do
        System.arraycopy(progressive,512*y,woven,512*(2*y+field),512)
        y += 1
      if left > 0 then System.arraycopy(progressive,512*line,woven,512*(2*line+field),left*2)
      tallFrame = true
    val start = 512*(if tallFrame then line*2+field else line)
    val output = pixels
    if left == 0 || (r(0) & 128) != 0 then
      resetHorizontal()
      priorClip = false
      priorMath = false
    if (r(0) & 128) != 0 then
      if render then
        val scale = if wideFrame then 2 else 1
        java.util.Arrays.fill(output,start+left*scale,start+right*scale,0xff000000)
      return
    val priority = mode match
      case 0 | 1 => normal
      case 6 => single
      case 7 => if (r(51) & 64) != 0 then affine else single
      case _ => two
    val from = if high then left*2 else left
    val end = if high then right*2 else right
    val enabled = r(44) | r(45)
    val drawObj = (render || fetch) && (enabled & 16) != 0
    if !render && !fetch then return
    java.util.Arrays.fill(main,from,end,5 << 16)
    java.util.Arrays.fill(sub,from,end,5 << 16)
    if mode == 7 then mode7(line+1,priority,from,end)
    else
      var bg = 0
      while bg < 4 do
        val depth = depths(mode)(bg)
        if depth > 0 && ((enabled & (1 << bg)) != 0 || r(6) >= 16) then background(bg,line,depth,priority,from,end)
        bg += 1
    if drawObj then sprites(line,priority,from,end)
    val colors = Ppu.colors(r(0) & 15)
    var x = from
    while x < end do
      val pixel = colors(combine(x))
      if render then
        if wideFrame && !high then
          output(start+2*x) = pixel
          output(start+2*x+1) = pixel
        else output(start+x) = pixel
      x += 1

  private def selectLine(y: Int): Unit =
    if scanY != y then
      scanY = y
      cursor = 0
      resetHorizontal()
      paletteBus = 0

  private def advanceDisplay(y: Int,end: Int,render: Boolean,fetch: Boolean): Unit =
    if y <= 0 || y > height then return
    selectLine(y)
    if end > cursor then
      // Even a skipped raster segment can latch a mosaic pixel that drives
      // a later CGRAM access. Only its final group survives the write.
      val sample = fetch || (!render && end < 256 && (r(6) != 0 || mode == 7))
      val start = if !render && sample && mode != 7 then end-1 else cursor
      span(y-1,start,end,render,sample)
      cursor = end
    else if !render && fetch && end > 0 && mode != 7 then
      span(y-1,end-1,end,false,true)

  private[scsnes] def finish(y: Int,render: Boolean): Unit =
    advanceDisplay(y,256,render,false)

  private def advanceObjects(y: Int,end: Int): Unit =
    if y < height then objects.advance(y,end,oa,field)

  private[scsnes] def endLine(y: Int): Unit =
    checkOamReload(y,340)
    advanceObjects(y,340)

  private[scsnes] def readAt(reg: Int,x: Int,y: Int,open: Int,latchEnabled: Boolean,render: Boolean): Int =
    checkOamReload(y,x)
    if reg == 56 || reg == 62 then advanceObjects(y,x+1)
    if reg == 59 && x >= 22 && x < 274 then advanceDisplay(y,x-21,render,true)
    read(reg,x,y,open,latchEnabled)

  private[scsnes] def writeAt(reg: Int,data: Int,x: Int,y: Int,render: Boolean,previous: Int): Unit =
    checkOamReload(y,x)
    if reg == 0 && ((previous ^ data) & 128) != 0 then
      advanceObjects(y,x)
      val old = r(0)
      r(0) = previous
      advanceObjects(y,x+1)
      r(0) = old
    else if reg <= 4 || reg == 51 then advanceObjects(y,x+1)
    if reg == 51 && y > height && y <= 239 && (data & 4) != 0 && x >= 22 then
      // Dots already scanned during blanking cannot be drawn retroactively.
      selectLine(y)
      cursor = cursor.max((x-21).min(256))
      priorClip = false
      priorMath = false
    if y > 0 && y <= height && x >= 22 then
      val end = (x-21).min(256)
      // A CPU write to INIDISP briefly exposes the previous data bus
      // value. Approximate the pulse as one dot, before the new byte.
      if reg == 0 && x < 278 && ((previous ^ data) & 143) != 0 then
        advanceDisplay(y,end-1,render,false)
        val old = r(0)
        r(0) = previous
        advanceDisplay(y,end,render,false)
        r(0) = old
      else if reg == 34 && (cg & 1) != 0 then
        advanceDisplay(y,end,render,true)
      else if reg <= 20 || (reg >= 26 && reg <= 32) || reg >= 35 then
        advanceDisplay(y,end,render,false)
    write(reg,data,y,x)

  def draw(line: Int,render: Boolean = true): Unit =
    objects.begin(line,oa)
    endLine(line)
    span(line,0,256,render,false)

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
