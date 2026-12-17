package scsnes

import java.nio.{ByteBuffer,file}
import java.security.MessageDigest
import java.util.HexFormat

/** Public undisbeliever ROMs. Compare variants on the same input, and
  * keep separate regression snapshots for the scrolling and text scenes. */
object RasterChecks:
  private val dir = file.Path.of("target/rom-tests/raster")
  private val seen = scala.collection.mutable.Set.empty[String]
  private val white = 0xffffff
  private val size = 256*224

  private def scene(name: String,frames: Int = 75): Array[Int] =
    seen += name
    val path = dir.resolve(name+".sfc")
    val m = new Machine(Cartridge.load(path))
    val full = new Machine(Cartridge.load(path))
    for i <- 1 to frames do
      m.frame(i == frames)
      full.frame(true)
      require(m.cpu.pc == full.cpu.pc && m.cpu.pb == full.cpu.pb &&
        java.util.Arrays.equals(m.wram,full.wram) &&
        java.util.Arrays.equals(m.ppu.r,full.ppu.r) &&
        java.util.Arrays.equals(m.ppu.palette,full.ppu.palette) &&
        java.util.Arrays.equals(m.ppu.oam,full.ppu.oam) &&
        java.util.Arrays.equals(m.ppu.vram,full.ppu.vram),s"$name state diverged after frame $i")
    require(java.util.Arrays.equals(m.ppu.pixels,full.ppu.pixels),s"$name frame skip")
    val p = m.ppu
    require(!m.cpu.stopped && p.width == 256 && p.rows == 224,name)
    Array.tabulate(size)(i => p.pixels((i/256)*512+(i%256)) & white)

  private def display(): Unit =
    val control = scene("inidisp_hammer_0f0f")
    require(control.count(_ == 0x5a3129) > 40000 && control.count(_ == 0xfff731) > 3000)
    // The previous bus byte can dim a dot, blank the display, or disturb
    // sprite evaluation. No fixed phase or analog brightness is assumed.
    def changes(key: String): (Int,Int) =
      val pixels = scene("inidisp_"+key)
      var black, other = 0
      for i <- pixels.indices if pixels(i) != control(i) do
        if pixels(i) == 0 then black += 1 else other += 1
      (black,other)
    val (black,dim) = changes("hammer_0f")
    require(black == 0 && dim > 2000,"STA absolute")
    val (dark,lit) = changes("hammer_0f00")
    require(dark > 2000 && lit == 0,"STX with zero low byte")
    for key <- Seq("hammer_0f8f","hammer_0f8f_fast","hammer_0f_long") do
      val (stripe,dropout) = changes(key)
      require(stripe > 2000 && dropout > 100,key)
    val (holes,missing) = changes("d7_glitch_test")
    require(holes == 0 && missing > 100,"D7 during OBJ evaluation")
    val inverse = scene("inidisp_hammer_8f0f").count(_ != 0)
    require(inverse > 1000 && inverse < 6000,"brief unblank")
    val mid = scene("inidisp_enable_display_mid_frame")
    require(mid.take(88*256).forall(_ == 0),"blank rows")
    val edge = mid.slice(88*256,89*256)
    require(edge.head == 0 && edge.last != 0,"partial line on unblank")
    // OAM evaluation was disabled at the beginning of line 88. The
    // missing sprites persist on line 89, then rejoin the control.
    require(!mid.slice(89*256,90*256).sameElements(control.slice(89*256,90*256)),"OBJ delay")
    require(mid.drop(90*256).sameElements(control.drop(90*256)),"display recovery")
    val delay = scene("inidisp_brightness_delay")
    val split = delay.grouped(256).count(row => row.exists(_ == 0) && row.exists(_ == white))
    require(split == 14 && delay.count(_ == white) > 27000,s"brightness delay: $split")
    val unblanked = scene("inidisp_forgot_to_force_blank")
    require(unblanked.count(_ == 0xfff731) > 30000 && unblanked.count(_ == 0xffce31) > 18000)
    val early = scene("inidisp_fadein_fadeout",15)
    val late = scene("inidisp_fadein_fadeout")
    require(early.indices.count(i => early(i) != late(i)) > 10000)
    require(early.indices.forall(i => (early(i) == 0) == (late(i) == 0)))

  private def hdma(): Unit =
    val reference = scene("hdma-21ff-glitch")
    require(reference.sameElements(scene("hdma-21ff-2100-0f-glitch")),"HDMA D7 clear")
    // Some variants alternate the brightness each line. Compare horizontal
    // color transitions to distinguish missing OBJ pixels from dimming.
    for (name,glitch) <- Seq("2100-glitch-2ch-0a" -> false,"2100-glitch-2ch-81" -> true,
                             "2100-glitch" -> true,"21ff-2100-glitch" -> true) do
      val out = scene("hdma-"+name)
      def edge(p: Array[Int],i: Int) = p(i) != p(i-1)
      val changed = out.indices.filter(i => i%256 != 0 && edge(out,i) != edge(reference,i))
      require(changed.nonEmpty == glitch && changed.forall(i => i/256 >= 83 && i/256 <= 140),name)
      if name.contains("2ch") then require(out.indices.count(i => out(i) != reference(i)) > 27000,name)

  private def remapping(): Unit =
    val masks = for depth <- Seq(1,2,4,8) yield
      val prefix = s"vmain-${depth}bpp-"
      val frames = if depth == 8 then 150 else 75
      val base = scene(prefix+"no-remapping",frames)
      val extra = depth match
        case 2 => Seq("split-with-remapping")
        case 4 => Seq("no-remapping-word","with-remapping-word")
        case _ => Seq.empty
      for variant <- "with-remapping" +: extra do
        require(scene(prefix+variant,frames).sameElements(base),prefix+variant)
      require(base.count(_ != 0) == 13502 && base.distinct.length >= depth+1,prefix)
      base.map(_ != 0)
    require(masks.tail.forall(_.sameElements(masks.head)),"bitplane coverage")
    val image = scene("vmain-mode7-image-no-remapping")
    require(image.distinct.length == 13 && image.count(_ != 0) == 13512)
    for variant <- Seq("tilemap","with-10bit-remapping","with-8bit-remapping") do
      require(scene("vmain-mode7-image-"+variant).sameElements(image),variant)
    for (name,columns) <- Seq("columns" -> true,"rows" -> false) do
      val map = scene("vmain-mode7-tilemap-"+name)
      require(map.indices.forall { i =>
        val coord = if columns then i%256 else i/256
        map(i) == (if coord < 72 then white else 0)
      },name)

  private def snapshots(): Unit =
    // Locally reviewed frames, not captures of a physical console.
    val expected = Seq(
      "object-dropout-test" -> "a7719b099678edbc2e6d527682220e3ecde256ef32ab434cdfc2a0f159887bcf",
      "textbuffer-hello-world" -> "c4195431d57bb901f0e08b1cca7eb8d0865ca09c02046f423bb5d766b04e210b",
      "vmain-1bpp-tiles-0" -> "4ded6748312392d9fff5b4383f878e37c64b09bb5dfc077ab78d9f8793915d6e",
      "vmain-1bpp-tiles-1" -> "d2cafadf1e62e151eaccf165e95c0926b9cd2ba183a49f362455667de301c6d2",
      "vmain-horizontal-scrolling" -> "0849f3ce979c9288d0b399b9f4843427670448fc80cf58e91b6baf8b6ccc3660",
      "vmain-vertical-scrolling-2-rows" -> "3d41f6de8d551de82be54e72b27a72af1210a1fe0ada5a0324bea90113a8ce23",
      "vmain-vertical-scrolling" -> "493a5346029d6180e4b7668b3c57596c0f2e13d38f311db663a46b8d8c42c651",
      "vram-writes-without-dma" -> "88e01dd63e962a392fd57498007cda10ecdc4cd76c3d5036bae9c9cd39d15c54",
      "window-mask-logic" -> "0366c7fc252cdd4ed6eef4d90243f8a80a97e0c7bb8fd5b005c5cf8535c13792",
      "window-precalculated-single" -> "58376170ca0e115ac1f8712ae9b6c3a19a3cbbff7bb71c5be0f24afa84516caa",
      "window-precalculated-symmetrical" -> "3c86b89d414a5bbb055563e5f309f09577ab58f2576660f86051485c9db4e331",
      "window-shapes-single" -> "14b7c9c9106df1e03cf6b62f469ade3eba98fa2207453beaeda722611446001e"
    )
    for (name,hash) <- expected do
      val data = ByteBuffer.allocate(4*size)
      scene(name).foreach(p => data.putInt(0xff000000 | p))
      val actual = HexFormat.of().formatHex(MessageDigest.getInstance("SHA-256").digest(data.array()))
      require(actual == hash,s"$name frame 75: $actual")

  def main(args: Array[String]): Unit =
    display()
    hdma()
    remapping()
    snapshots()
    require(seen.size == 47,s"checked ${seen.size} ROMs")
    println("Raster 47 ROMs passed: INIDISP, HDMA, OBJ, VMAIN, Mode 7, windows, scrolling and frame skip")
