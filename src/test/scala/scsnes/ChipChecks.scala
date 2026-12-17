package scsnes

import java.nio.file.{Files,Path}
import scala.jdk.CollectionConverters.*

object ChipChecks:
  def main(args: Array[String]): Unit =
    val root = Path.of(args.headOption.getOrElse("target/rom-tests"))
    val files = Files.list(root.resolve("gsu"))
    val tests = try files.iterator().asScala.filter(_.toString.endsWith(".sfc")).toList.sorted finally files.close()
    val failures = tests.filterNot { path =>
      val m = new Machine(Cartridge.load(path))
      require(m.cart.superFx)
      for n <- 0 until 130 do m.frame(n >= 128)
      val text = m.ppu.vram.iterator.drop(0x7c00).map(v => (v & 255).toChar).mkString
      val pass = "PASS".r.findAllIn(text).length
      val fail = text.contains("FAIL")
      val colors = m.ppu.pixels.distinct.length
      val isDraw = path.toString.contains("BPP")
      println(s"${path.getFileName} pass=$pass fail=$fail colors=$colors")
      if isDraw then
        val white = m.ppu.pixels.count(_ == 0xffffffff)
        if path.toString.contains("FillPoly") then white == 1985
        else if path.toString.contains("PlotLine") then white >= 180
        else white > 0
      else pass >= (if path.toString.contains("CACHEINJECT") then 2 else 14) && !fail
    }
    println(s"GSU ${tests.length} tested, ${failures.length} failed")
    require(tests.length == 40 && failures.isEmpty,failures.mkString(", "))
    val m = new Machine(Cartridge.load(root.resolve("speed.sfc")))
    require(m.cart.sa1)
    for n <- 0 until 240 do m.frame(n >= 238)
    val chip = m.expansion.asInstanceOf[Sa1]
    println(f"SA-1 PC=${chip.cpu.pb | chip.cpu.pc}%06x, display colors=${m.ppu.pixels.distinct.length}")
    require(!chip.cpu.stopped && chip.cpu.pc != 0 && m.ppu.pixels.distinct.length > 2)
    for name <- Seq("superfx_3d","superfx_game_skeleton","sa1_starfield","dsp1_ground") do
      val demo = new Machine(Cartridge.load(root.resolve(name+".sfc")))
      require(demo.expansion != null)
      for _ <- 1 to 160 do demo.frame()
      val pixels = demo.ppu.pixels
      val before = pixels.clone()
      demo.pads(0) = 0x0100
      for _ <- 1 to 45 do demo.frame()
      val changed = pixels.indices.count(i => pixels(i) != before(i))
      println(s"$name: ${pixels.distinct.length} colors, $changed changed pixels")
      require(!demo.cpu.stopped && changed > 0 && pixels.distinct.length >= 3)
