package scsnes

import java.nio.file.Path

/** Independent scene expectations from the NESER test ROM sources.
  * Coordinates are output pixels, with 224 visible rows (no line doubling). */
object PpuChecks:
  private case class Color(r: Int,g: Int,b: Int):
    def rgb(bright: Int = 15): Int =
      def scale(n: Int) = math.round(n * (255.0 * bright) / 465).toInt
      (scale(r) << 16) | (scale(g) << 8) | scale(b)
    def blend(other: Color,subtract: Boolean,half: Boolean): Color =
      def channel(a: Int,b: Int) =
        val value = if subtract then a-b else a+b
        (if half then value/2 else value).max(0).min(31)
      Color(channel(r,other.r),channel(g,other.g),channel(b,other.b))

  private class Scene(val name: String,w: Int = 256):
    val m = new Machine(Cartridge.load(Path.of("target/rom-tests/ppu",name+".sfc")))
    private var frame = 0
    def advance(to: Int): Unit =
      while frame < to do
        frame += 1
        m.frame(frame == to)
      require(!m.cpu.stopped && m.ppu.width == w && m.ppu.rows == 224,name)
    advance(32)
    def pixel(x: Int,y: Int) = m.ppu.pixels(y*512+x) & 0xffffff
    def check(x: Int,y: Int,expected: Int): Unit =
      val actual = pixel(x,y)
      require(actual == expected,f"$name frame $frame ($x,$y): $actual%06x expected $expected%06x")
    def screen(expected: (Int,Int) => Int): Unit =
      for y <- 0 until 224; x <- 0 until w do check(x,y,expected(x,y))

  private val stripes = Array(0xff0000,0x00ff00,0x0000ff,0xffff00,0xff00ff,0x00ffff,0xffffff,0xff8400)
  private val bands = Array(0x7b2121,0x217b21,0x21217b,0x7b7b21,0x7b217b,0x217b7b,0x7b7b7b,0x7b4221)
  private val bg = Color(2,2,2).rgb()
  private def hires(): Unit =
    new Scene("hires-hdma-setini",512).screen { (x,y) =>
      if y >= 100 && x%2 == 0 then bands((y/8)%8) else stripes((x/16)%8)
    }
    new Scene("hires-hdma-bgmode",512).screen { (x,y) =>
      if y < 100 then stripes((x/16)%8)
      else if x%2 == 1 then stripes.lift((x/16)%8 + x/8%2).getOrElse(bg)
      else
        // Mode 5 reinterprets the shared 4bpp tiles as pairs of 2bpp tiles.
        val tile = (y/8)%8+1+x/8%2
        val c = (if tile%2 == 0 then tile/2 else tile/2 >> 2) & 3
        if c == 0 then bg else stripes(3+c)
    }

  private def mathScenes(): Unit =
    val backdrop = Color(4,8,12)
    val black = Color(0,0,0)
    def grey(n: Int) = Color(n,n,n)
    val bars = Array(Color(8,16,24),grey(31),grey(15),Color(1,3,5),black,grey(16),
      Color(30,1,17),Color(15,0,31),backdrop)
    val rows = Array(grey(8),grey(16),grey(31),grey(1),Color(0,2,4),grey(17),Color(1,30,14),Color(0,31,1))
    for name <- Seq("add-clamp","sub-floor","add-half","sub-half","fixed-add","fixed-sub-half",
        "sub-backdrop","window-clip","obj-palettes") do
      val s = new Scene("cm-"+name)
      val fixed = name match
        case "fixed-add" => Color(31,16,8)
        case "fixed-sub-half" => grey(9)
        case "sub-backdrop" => Color(20,0,20)
        case _ => black
      val subtract = Set("sub-floor","sub-half","fixed-sub-half")(name)
      val half = name.endsWith("half") || name == "sub-backdrop" || name == "obj-palettes"
      for x <- 0 until 256; y <- 0 until 224 by 3 do
        val main = bars((x/24).min(8))
        val sub = y/24
        val present = sub < 8 && (name != "sub-backdrop" || (x >= 80 && x < 176))
        val rhs = if present && !name.startsWith("fixed") then rows(sub) else fixed
        val expected =
          if name == "window-clip" then (if x >= 64 && x < 192 then rhs else main)
          else if name == "obj-palettes" && y >= 56 && y < 64 && x >= 16 && x < 220 && (x-16)%28 < 8 then
            grey(if x < 128 then 20 else 25)
          else main.blend(rhs,subtract,half && (present || name.startsWith("fixed")))
        s.check(x,y,expected.rgb())
    new Scene("win-layer-masks").screen { (x,y) =>
      if x < 64 then bars(x/24).rgb() else rows.lift(y/24).getOrElse(backdrop).rgb()
    }
    val levels = new Scene("brightness-steps")
    for n <- 0 to 18 do
      levels.advance(64*n+32)
      for i <- bars.indices do levels.check(i*24,6,(if i == 8 then rows(0) else bars(i)).rgb(if n == 18 then 0 else n.min(15)))

  private def mode7(): Unit =
    def map(x: Int,y: Int): Int =
      if x < 8 || x >= 1016 || y < 8 || y >= 1016 then 0xffffff
      else if (x < 128 || x >= 896) && (y < 128 || y >= 896) then stripes(x/896+2*(y/896))
      else if (x >= 496 && x < 528) || (y >= 496 && y < 528) then 0xff00ff
      else if (x/64+y/64)%2 == 1 then 0x00ffff else 0x313131
    for mode <- Seq("identity","flip-h","flip-v","mosaic","rot30","scale-wrap","scale-color0","scale-tile0") do
      new Scene("m7-"+mode).screen { (x,row) =>
        val y = row+1
        mode match
          case "identity" => map(x,y)
          case "flip-h" => map(255-x,y)
          case "flip-v" => map(x,255-y)
          case "mosaic" => map(x/16*16,row/16*16+1)
          case "rot30" =>
            val u = 222*(x-128)+128*(y-112)
            // The PPU truncates each matrix product to quarter pixels.
            val v = (222*y & ~63)+(-222*112 & ~63)-128*(x-128)
            map(512+(u >> 8),512+(v >> 8))
          case "scale-color0" if x >= 128 || y >= 128 => 0x000031
          case "scale-tile0" if x >= 128 || y >= 128 => 0xff8400
          case _ => map(x%128*8,y%128*8)
      }

  private def offsets(): Unit =
    for mode <- Seq("m2-bg1-h","m2-fine-hofs","m2-bg1-v","m2-bg2-select","m4","m6") do
      val scene = new Scene("opt-"+mode,if mode == "m6" then 512 else 256)
      // Reset leaves BG3VOFS at -1, placing the H row in the V slot.
      // Check the unmodified ROM, then select rows 0/1 as in the scene docs.
      mode match
        case "m2-bg1-h" => scene.check(24,0,stripes(3))
        case "m2-bg1-v" => scene.check(16,4,stripes(0))
        case "m2-fine-hofs" => scene.check(11,0,stripes(2))
        case "m2-bg2-select" => scene.check(16,0,stripes(0))
        case "m4" => scene.check(24,0,stripes(3))
        case "m6" => scene.check(33,0,stripes(3))
      scene.m.ppu.write(18,0)
      scene.m.ppu.write(18,0)
      scene.advance(33)
      scene.screen { (x,row) =>
        val col = (x + (if mode == "m2-fine-hofs" then 5 else 0))/8
        val j = col-1
        val y = row
        mode match
          case "m2-bg1-h" => stripes((col+(if j%2 == 0 then j else 0))%8)
          case "m2-fine-hofs" => stripes((col+j.max(0))%8)
          case "m2-bg1-v" => stripes(((y+(if j >= 0 && j%4 != 3 then 4*j+1 else 0))/8)%8)
          case "m2-bg2-select" =>
            val second = col%2 == 1
            val apply = j >= 0 && (j%3 == 2 || (if second then j%3 == 0 else j%3 == 1))
            (if second then bands else stripes)((if apply then (y+1)/8+j else y/8)%8)
          case "m4" =>
            val dx = if j%2 == 0 then j else 0
            val dy = if j%2 == 1 then 4*j+1 else 0
            stripes((col+dx+(y+dy)/8)%8)
          case "m6" =>
            val column = x/16
            val offset = (column-1).max(0)
            val v = if column == 0 then y else y+1+4*offset
            val tile = (column+offset+v/8)%8 + col%2
            if x%2 == 0 || tile == 8 then bg else stripes(tile)
      }

  private def sprites(): Unit =
    val colors = Array(0xcc3333,0xccad33,0x80cc33,0x33cc59,0x33cccc,0x3359cc,0x8033cc,0xcc33a6)
      .map(c => Color(c >> 19,(c >> 11)&31,(c >> 3)&31).rgb())
    def glyph(s: Scene,x: Int,y: Int,pal: Int): Unit =
      val ink = for i <- 0 until 8; j <- 0 until 8 if s.pixel(x+i,y+j) != 0 yield s.pixel(x+i,y+j)
      require(ink.nonEmpty && ink.forall(_ == colors(pal)),s"${s.name} glyph at ($x,$y) palette $pal")
    val sizes = Seq((8,8,16,16),(8,8,32,32),(8,8,64,64),(16,16,32,32),
      (16,16,64,64),(32,32,64,64),(16,32,32,64),(16,32,32,32))
    for ((sw,sh,lw,lh),n) <- sizes.zipWithIndex do
      val s = new Scene("obj-size-grid-"+n)
      for (x,w,h,p) <- Seq((32,sw,sh,0),(128,lw,lh,4)) do
        for i <- 0 until w by 8; j <- 0 until h by 8 do glyph(s,x+i,64+j,p)
      for x <- 0 until 256; y <- 0 until 224 do
        if !(x >= 32 && x < 32+sw && y >= 64 && y < 64+sh) &&
            !(x >= 128 && x < 128+lw && y >= 64 && y < 64+lh) then s.check(x,y,0)
    val palette = new Scene("obj-palettes")
    for i <- 0 until 8 do glyph(palette,16+28*i,104,i)
    val clips = new Scene("oam-x8")
    glyph(clips,32,64,0)
    glyph(clips,248,64,1)
    glyph(clips,0,128,4)
    for y <- 128 until 160; x <- 16 until 256 do clips.check(x,y,0)
    val wrap = new Scene("obj-y-wrap")
    for y <- 0 until 16; x <- 0 until 16 do
      wrap.check(128+x,y,if wrap.pixel(64+x,80+y) == 0 then 0 else colors(1))
      wrap.check(192+x,y,if wrap.pixel(64+x,95-y) == 0 then 0 else colors(4))
    glyph(wrap,128,0,1)
    glyph(wrap,192,0,4)
    val priority = new Scene("obj-priority")
    val rotated = new Scene("first-sprite-rotation")
    val bgPrio = new Scene("obj-bg-priority")
    def contains(s: Scene,x: Int,y: Int,c: Int): Boolean =
      (0 until 8).exists(i => (0 until 6).exists(j => s.pixel(x+i,y+j) == c))
    for (s,x,p) <- Seq((priority,48,0),(priority,168,2),(rotated,48,2),(rotated,168,4)) do
      require(contains(s,x,105,colors(p)),s"${s.name} overlap at $x")
    for i <- 0 to 3 do
      val x = 24+56*i
      val c = colors(if i == 3 then 4 else i)
      require(contains(bgPrio,x,89,c))
      require(contains(bgPrio,x,97,c) == (i >= 2))
      require(contains(bgPrio,x,105,c) == (i == 3))

  def main(args: Array[String]): Unit =
    val checks = Seq("HDMA" -> (() => hires()),"color math" -> (() => mathScenes()),
      "Mode 7" -> (() => mode7()),"OPT" -> (() => offsets()),"OBJ" -> (() => sprites()))
    for (name,run) <- checks do
      run()
      println(s"NESER $name passed")
    println("NESER 41 PPU ROMs passed")
