package scsnes

class RasterSuite extends munit.FunSuite:
  private val red = 0xffff0000
  private val blue = 0xff0000ff
  private val black = 0xff000000

  private def display(): Ppu =
    val p = new Ppu(false)
    p.beginFrame()
    p.palette(0) = 31
    p.write(0,15)
    p

  test("Multiple INIDISP writes preserve earlier dots, including the previous bus pulse"):
    val p = display()
    p.writeAt(0,5,42,1,true,0)
    p.writeAt(0,128,72,1,true,128)
    p.writeAt(0,15,112,1,true,15)
    p.finish(1,true)
    for x <- 0 until 256 do
      val c = if x < 20 || x > 90 then red else if x == 20 || x > 50 then black else 0xff550000
      assertEquals(p.pixels(x),c,s"x=$x")

  test("COLDATA and color window boundaries only affect the remaining part of the row"):
    val p = display()
    p.write(49,32)
    p.write(37,0x20)
    p.write(38,100)
    p.write(39,119)
    p.writeAt(50,0x9f,61,1,true,0)
    p.writeAt(48,0x80,101,1,true,0)
    p.writeAt(49,0,131,1,true,0)
    p.finish(1,true)
    for x <- 0 until 256 do
      val c = if x < 40 || x >= 120 then red else if x < 100 then 0xffff00ff else if x < 110 then blue else black
      assertEquals(p.pixels(x),c,s"x=$x")

  private def bg(p: Ppu): Unit =
    p.write(44,1)
    p.write(7,4)
    p.palette(1) = 31 << 10
    java.util.Arrays.fill(p.vram,0,8,255)

  test("Vblank SETINI writes leave the completed field dimensions intact"):
    for overscan <- Seq(0,4); mode <- Seq(0,5,6) do
      val p = display()
      p.write(5,mode)
      p.write(51,overscan | 1)
      val lines = if overscan == 0 then 224 else 239
      for y <- 1 to lines do p.finish(y,true)
      p.write(51,overscan ^ 4)
      p.write(5,0)
      assertEquals(p.rows,lines*2)
      assertEquals(p.width,512)

  test("Interlaced low resolution repeats background rows but retains field-specific palette changes"):
    val p = display()
    bg(p)
    p.write(51,1)
    p.vram(1) = 0x80
    p.vram(2) = 0x40
    p.finish(1,true)
    p.beginFrame()
    p.palette(1) = 31 << 5
    p.finish(1,true)
    assertEquals(p.pixels.take(4).toList,List(blue,blue,red,red))
    assertEquals(p.pixels.slice(512,516).toList,List(0xff00ff00,0xff00ff00,red,red))

  test("Returning to overscan does not expose stale lines from two fields ago"):
    val p = display()
    p.write(5,5)
    for n <- 0 to 3 do
      if n > 0 then p.beginFrame()
      p.write(51,if n == 2 then 1 else 5)
      for line <- 1 to p.height do p.finish(line,true)
    assertEquals(p.rows,478)
    assertEquals(p.pixels(446*512),red)
    assertEquals(p.pixels(448*512),black)
    assertEquals(p.pixels(476*512),black)
    assertEquals(p.pixels(477*512),red)

  test("Late overscan leaves blanked rows black and preserves the opposite field"):
    for flags <- Seq(0,1,8,9); parity <- 0 to 1 do
      val p = display()
      p.write(51,flags | 4)
      for n <- 0 until 2+parity do
        for y <- 1 to 239 do p.finish(y,true)
        p.beginFrame()
      p.palette(0) = 31 << 10
      p.write(51,flags)
      for y <- 1 to 229 do p.finish(y,true)
      p.writeAt(51,flags | 4,85,230,true,flags)
      for y <- 230 to 239 do p.finish(y,true)
      val step = 1+(flags & 1)
      assertEquals(p.rows,239*step)
      for y <- 224 to 239; x <- 0 until p.width do
        val row = (y-1)*step
        val blank = y > 224 && (y < 230 || y == 230 && x < p.width/4)
        assertEquals(p.pixels((row+parity%step)*512+x),if blank then black else blue,s"$flags $parity $y $x")
        if step == 2 then assertEquals(p.pixels((row+1-parity)*512+x),red)

  test("BG1 through BG4 share fine horizontal scroll across intervening vertical writes"):
    for target <- 0 until 4; source <- 0 until 4 if source != target; fine <- 0 until 8 do
      val p = display()
      p.write(44,1 << target)
      p.write(7+target,4)
      p.palette(32*target+1) = 31 << 10
      p.vram(0x401) = 1
      p.vram(9) = 128 >> fine
      // The last vertical write supplies bits 3..7 but must leave bits 0..2 alone.
      p.write(13+2*source,0x20 | fine)
      p.write(14+2*source,8 | (fine ^ 7))
      p.write(13+2*target,0)
      p.finish(1,true)
      assertEquals(p.pixels(0),blue,s"BG$source -> BG$target fine=$fine")
      assertEquals(p.pixels(1),red)

  test("Modes 5 and 6 scale the shared fine scroll once and keep the selected row across raster writes"):
    for mode <- Seq(5,6); fine <- 1 to 7 do
      val p = display()
      p.write(5,mode)
      p.write(44,1)
      p.write(45,1)
      p.write(7,4)
      p.palette(1) = 31 << 10
      val shift = 2*fine
      p.vram(1+16*(shift/8)) = 128 >> (shift%8)
      p.writeAt(19,fine,24,1,true,0)
      p.writeAt(13,0,29,1,true,0)
      p.finish(1,true)
      assertEquals(p.pixels(shift),blue)
      assertEquals(p.pixels(16),blue)
      assertEquals(p.pixels(16+shift),red)

  test("Interlaced modes 5 and 6 double the one-based scanline before adding field and scroll"):
    for mode <- Seq(5,6); mosaic <- Seq(false,true); scroll <- Seq(0,3); overscan <- Seq(false,true) do
      val p = display()
      p.write(5,mode)
      p.write(51,if overscan then 5 else 1)
      p.write(44,1)
      p.write(45,1)
      p.write(7,4)
      p.write(14,scroll)
      p.write(14,0)
      if mosaic then p.write(6,0x21)
      // Encode the source row modulo eight in the tile's three low planes.
      for i <- 0 until 8 do
        p.vram(i) = (if (i & 1) != 0 then 255 else 0) | (if (i & 2) != 0 then 0xff00 else 0)
        p.vram(i+8) = if (i & 4) != 0 then 255 else 0
        // A 16-pixel map entry fetches the adjacent tile for its right half.
        p.vram(i+16) = p.vram(i)
        p.vram(i+24) = p.vram(i+8)
        p.palette(i) = (if (i & 1) != 0 then 31 else 0) |
          (if (i & 2) != 0 then 992 else 0) | (if (i & 4) != 0 then 31744 else 0)
      val lines = if overscan then 239 else 224
      for field <- 0 to 1 do
        if field == 1 then p.beginFrame()
        for y <- 1 to lines do p.finish(y,true)
      for y <- 1 to lines; field <- 0 to 1 do
        val source = (if mosaic then 2*(1+((y-1)/3)*3) else 2*y+field) + scroll
        val expected = black | (if (source & 1) != 0 then 0xff0000 else 0) |
          (if (source & 2) != 0 then 0xff00 else 0) | (if (source & 4) != 0 then 255 else 0)
        val start = ((y-1)*2+field)*512
        for x <- Seq(1,2,511) do
          assertEquals(p.pixels(start+x),expected,s"mode=$mode mosaic=$mosaic scroll=$scroll y=$y field=$field x=$x")

  test("Mixed interlace preserves both fields and the prefix across BGMODE changes"):
    for mode <- Seq(5,6) do
      val p = display()
      for field <- 0 to 1 do
        if field == 1 then p.beginFrame()
        p.write(51,1)
        p.palette(0) = if field == 0 then 31 else 31 << 10
        p.finish(1,true)
        p.writeAt(5,mode,53,2,true,0)
        p.palette(0) = 31 << 5
        p.writeAt(5,0,149,2,true,0)
        p.palette(0) = if field == 0 then 31 << 10 else 31
        p.finish(2,true)
        p.finish(3,true)
        p.write(51,0)
        assertEquals((p.width,p.rows),(512,448))
      for field <- 0 to 1; x <- 0 until 512 do
        val first = if field == 0 then red else blue
        val last = if field == 0 then blue else red
        assertEquals(p.pixels(field*512+x),first)
        assertEquals(p.pixels((field+2)*512+x),if x < 64 then first else if x < 256 then 0xff00ff00 else last)
        assertEquals(p.pixels((field+4)*512+x),last)
      p.beginFrame()
      p.finish(1,true)
      assertEquals((p.width,p.rows),(256,224))

  test("Switching pseudo-hires twice preserves the line prefix and all previous lines"):
    val p = display()
    bg(p)
    p.finish(1,true)
    p.writeAt(51,8,53,2,true,0)
    p.writeAt(51,0,149,2,true,0)
    p.finish(2,true)
    assertEquals(p.width,512)
    for x <- 0 until 512 do
      assertEquals(p.pixels(x),blue)
      assertEquals(p.pixels(512+x),if x >= 64 && x < 256 && x%2 == 0 then red else blue)

  test("CGRAM follows the winning pixel during display even when the frame is skipped"):
    for video <- Seq(true,false) do
      val p = display()
      bg(p)
      p.palette(4) = 0x1234
      p.write(33,4)
      assertEquals(p.readAt(59,22,1,0,true,video),0)
      assertEquals(p.readAt(59,24,1,0,true,video),124)
      p.writeAt(34,0x41,26,1,video,0)
      p.writeAt(34,0,30,1,video,0)
      assertEquals(p.palette(1),0x41)
      assertEquals(p.palette(5),0)
      p.writeAt(44,0,40,1,video,0)
      p.writeAt(33,4,45,1,video,0)
      assertEquals(p.readAt(59,50,1,0,true,video),31)
      assertEquals(p.readAt(59,274,1,0,true,video),0x12)
      p.finish(1,video)
      if video then
        assertEquals(p.pixels(8),blue)
        assertEquals(p.pixels(9),0xff081000)
        assertEquals(p.pixels(19),red)

  private def sprite(): Ppu =
    val p = display()
    for n <- 0 until 128 do p.oam(n*4+1) = 128
    p.oam(12) = 30
    p.oam(13) = 0
    p.palette(129) = 31 << 10
    java.util.Arrays.fill(p.vram,0,8,255)
    p.write(44,16)
    p

  test("The previous line supplies OBJ pixels and a one-dot blank can skip evaluation"):
    for pulse <- Seq(6,8,270,271) do
      val p = sprite()
      p.writeAt(0,15,pulse,0,true,143)
      p.endLine(0)
      p.oam(12) = 100
      p.vram(0) = 0
      p.finish(1,true)
      assertEquals(p.pixels(30),if pulse == 6 || pulse == 270 then red else blue,s"dot=$pulse")
      assertEquals(p.pixels(100),red)
      p.endLine(1)
      p.finish(2,true)
      assertEquals(p.pixels(100+512),blue)

  test("OAM reloads once at dot 10 of the first vblank line, including on skipped fields"):
    for overscan <- Seq(false,true); video <- Seq(false,true); high <- Seq(0,1) do
      val p = display()
      p.write(51,if overscan then 4 else 0)
      val y = p.height+1
      val base = high*512+6
      for i <- 0 to 5 do p.oam(base+i) = 20+i
      p.write(2,3)
      p.write(3,high)
      def read(x: Int) = p.readAt(56,x,y,0,true,video)
      assertEquals(read(1),20)
      assertEquals(read(9),21)
      assertEquals(read(10),20)
      assertEquals(read(12),21)
      p.endLine(y)
      assertEquals(p.readAt(56,10,y+1,0,true,video),22)

  test("OAM reload samples forced blank at dot 10 even without a port access at that dot"):
    for blank <- Seq(false,true); change <- Seq(9,11) do
      val p = display()
      p.write(2,4)
      p.oam(8) = 42
      p.oam(9) = 43
      assertEquals(p.readAt(56,1,225,0,true,false),42)
      if blank then p.writeAt(0,128,change,225,false,15)
      p.endLine(225)
      assertEquals(p.readAt(56,0,226,0,true,false),if blank && change < 10 then 43 else 42)

  test("OAM reload restarts a low-table write pair and follows SETINI at the boundary"):
    for change <- Seq(9,11); video <- Seq(false,true) do
      val p = display()
      p.write(2,4)
      p.writeAt(4,0x11,7,225,video,0)
      p.writeAt(4,0x22,10,225,video,0)
      assertEquals(p.oam(8),0)
      p.writeAt(4,0x33,13,225,video,0)
      assertEquals(p.oam.slice(8,10).toList,List(0x22,0x33))
      p.beginFrame()
      p.write(51,4)
      p.writeAt(51,0,change,225,video,4)
      assertEquals(p.readAt(56,15,225,0,true,video),if change < 10 then 0x22 else 0)

  test("OAM low and high ports alias the evaluated object and retain the CPU pointer"):
    val p = sprite()
    p.write(2,30)
    assertEquals(p.readAt(56,20,0,0,true,false),30)
    assertEquals(p.readAt(56,22,0,0,true,false),0)
    p.writeAt(4,77,24,0,false,0)
    p.writeAt(4,4,26,0,false,0)
    assertEquals(p.oam(12),77)
    assertEquals(p.oam(13),4)
    assertEquals(p.oam(62),0)
    p.writeAt(3,1,32,0,false,0)
    p.writeAt(4,42,36,0,false,0)
    assertEquals(p.oam(512),42)
    p.writeAt(0,128,38,0,false,128)
    p.writeAt(4,5,40,0,false,0)
    assertEquals(p.oam(541),5)

  test("OBSEL 6 and 7 select the correct rectangular OBJ rows in both fields"):
    for size <- Seq(6,7); large <- Seq(false,true); interlace <- Seq(false,true); flip <- Seq(false,true) do
      val p = sprite()
      p.write(1,size << 5)
      p.write(51,if interlace then 2 else 0)
      p.oam(15) = if flip then 128 else 0
      p.oam(512) = if large then 128 else 0
      val width = if large then 32 else 16
      val height = if large then (if size == 6 then 64 else 32) else if interlace then 16 else 32
      // The single lit pixel per row encodes its position within a square.
      for row <- 0 until 64 do
        val tile = 16*(row/8)+(row%width)/8
        p.vram(tile*16+row%8) = 128 >> (row%8)
      for field <- 0 to 1 do
        if field == 1 then p.beginFrame()
        for line <- 0 to 64 do
          p.draw(line)
          val row = if interlace then 2*line+field else line
          val lit = if flip then width-1-row%width else row%width
          for x <- 0 to width do
            val expected = if row < height && x == lit then blue else red
            assertEquals(p.pixels(line*512+30+x),expected,
              s"size=$size large=$large interlace=$interlace flip=$flip field=$field line=$line x=$x")

  test("Short interlaced OBJ rows stop contributing to both overflow flags on skipped frames"):
    for size <- Seq(6,7); y <- Seq(0,252); dy <- Seq(7,8) do
      val p = display()
      p.write(1,size << 5)
      p.write(51,2)
      for n <- 0 until 128 do p.oam(4*n+1) = if n < 33 then y else 128
      val line = (y+dy)&255
      val flags = p.readAt(62,339,line,0,true,false) & 192
      assertEquals(flags,if dy == 7 then 192 else 0,s"size=$size y=$y dy=$dy")

  test("OBJ priority rotation wraps from 127 to 0 and preserves transparent holes"):
    for rotate <- Seq(false,true) do
      val p = display()
      for n <- 1 until 127 do p.oam(4*n+1) = 128
      p.write(44,16)
      p.write(2,254)
      p.write(3,if rotate then 128 else 0)
      p.palette(129) = 31 << 10
      p.palette(130) = 31 << 5
      p.oam(3) = 48 // Higher OBJ-to-BG priority must not change OBJ-to-OBJ order.
      p.oam(510) = 1
      p.vram(0) = 255
      p.vram(16) = 0x8000
      p.draw(0)
      assertEquals(p.pixels(0),if rotate then 0xff00ff00 else blue)
      assertEquals(p.pixels(1),blue)

  test("Only X=-256 consumes fetch slots when a 16-pixel OBJ is entirely off the left edge"):
    for left <- Seq(-256,-255,-16,-15) do
      val p = display()
      p.write(1,3 << 5)
      p.write(44,16)
      p.palette(129) = 31 << 10
      p.vram(0) = 255
      p.oam(0) = 80
      for n <- 1 until 128 do
        if n <= 17 then
          p.oam(n*4) = left & 255
          p.oam(512+n/4) |= 1 << (2*(n%4))
        else p.oam(4*n+1) = 128
      p.draw(0)
      // Seventeen invisible pairs exhaust all 34 slots before OBJ 0.
      assertEquals(p.read(62,339,0,0) & 192,if left == -256 then 128 else 0)
      assertEquals(p.pixels(80),if left == -256 then red else blue)

  test("Range and time overflow are observable at different phases without rendering"):
    val p = display()
    p.write(1,3 << 5)
    def flags(x: Int) = p.readAt(62,x,0,0,true,false) & 192
    assertEquals(flags(62),0)
    assertEquals(flags(64),64)
    assertEquals(flags(337),64)
    assertEquals(flags(338),192)
    p.beginFrame()
    assertEquals(flags(0),0)

  test("CPU writes to INIDISP while the beam is moving change the first visible row"):
    val rom = new Array[Byte](65536)
    rom(0x7fd5) = 32
    rom(0x7fd7) = 6
    rom(0x7ffd) = 0x80.toByte
    // NOPs reach the first picture line, STA turns brightness down, STP holds it.
    val program = Array.fill(110)(0xea) ++ Array(0xa9,5,0x8d,0,0x21,0xdb)
    program.indices.foreach(i => rom(i) = program(i).toByte)
    val m = new Machine(Cartridge.parse(rom))
    m.ppu.write(0,15)
    m.ppu.palette(0) = 31
    m.frame(true)
    val row = m.ppu.pixels.take(256)
    assertEquals(row.head,red)
    assertEquals(row.last,0xff550000)
    assertEquals(row.count(_ == 0xff110000),1)
    assertEquals(m.ppu.pixels(512),0xff550000)
