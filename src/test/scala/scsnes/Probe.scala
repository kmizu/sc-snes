package scsnes

import java.nio.file.Path
import java.awt.image.BufferedImage
import javax.imageio.ImageIO

/** Headless ROM runner. Emits observations without treating activity as a pass. */
object Probe:
  def main(args: Array[String]): Unit =
    for name <- args.tail do
      val file = Path.of(name)
      val m = new Machine(Cartridge.load(file))
      val cpu = m.cpu
      val start = System.nanoTime()
      var peak, n = 0
      val frames = args(0).toInt
      val fullVideo = sys.props.contains("fullVideo")
      val script = sys.props.getOrElse("buttons","").split(",").filter(_.nonEmpty).map { entry =>
        val parts = entry.split(":")
        (parts(0).toInt,parts(1).toInt,Integer.parseInt(parts(2),16))
      }
      while n < frames do
        m.pads(0) = script.foldLeft(0){ case (v,(from,to,mask)) =>
          if n >= from && n < to then v | mask else v
        }
        m.frame(fullVideo || frames < 100 || n >= frames-2)
        val dsp = m.apu.dsp
        var i = 1
        while i < dsp.samples*4 do
          peak = math.max(peak,math.abs(dsp.pcm(i).toInt))
          i += 2
        n += 1
      val sec = (System.nanoTime()-start)*1e-9
      val p = m.ppu
      val image = new BufferedImage(p.width,p.rows,BufferedImage.TYPE_INT_RGB)
      image.setRGB(0,0,p.width,p.rows,p.pixels,0,512)
      ImageIO.write(image,"png",Path.of("target",file.getFileName.toString+".png").toFile)
      val state = m.wram.slice(16,33).map(v => f"$v%02x").mkString
      val ports = m.apu.output.map(v => f"$v%02x").mkString
      val text = p.vram.slice(50,57).map(b => (b & 255).toChar).mkString
      println(f"${file.getFileName} ${m.cart.mapping} PC=${cpu.pb | cpu.pc}%06x SPC=${m.apu.pc}%04x $ports WRAM=$state '$text' peak=$peak $sec%.3fs")
