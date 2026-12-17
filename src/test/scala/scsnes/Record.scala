package scsnes

import java.nio.file.{Files,Path}
import java.io.BufferedOutputStream
import java.nio.{ByteBuffer,ByteOrder}

/** Deterministic input replay with lossless video and stereo audio for offline
  * encoding. The original SRAM and the user's save directory stay untouched.
  * Input lines contain a duration in frames and a hexadecimal JOY1 mask.
  */
object Record:
  def main(args: Array[String]): Unit =
    require(args.length == 5, "ROM, SRAM directory, input file, start frame, output directory")
    val cart = Cartridge.load(Path.of(args(0)))
    cart.restore(Path.of(args(1)))
    val m = new Machine(cart)
    val skip = args(3).toInt
    val dir = Files.createDirectory(Path.of(args(4)))
    val video = new BufferedOutputStream(Files.newOutputStream(dir.resolve("video.bgra")))
    val audio = new BufferedOutputStream(Files.newOutputStream(dir.resolve("audio.s16le")))
    val buf = ByteBuffer.allocate(512*224*4).order(ByteOrder.LITTLE_ENDIAN)
    val pixels = buf.asIntBuffer()
    var frame = 0
    try
      for line <- Files.readString(Path.of(args(2))).linesIterator if line.nonEmpty do
        val parts = line.split(" ")
        m.pads(0) = Integer.parseInt(parts(1),16)
        for _ <- 0 until parts(0).toInt do
          m.frame()
          if frame >= skip then
            val p = m.ppu
            require(p.rows == 224, "Capture requires 224-line video")
            if p.width == 512 then pixels.put(0,p.pixels,0,512*224)
            else
              var i = 0
              while i < 512*224 do
                pixels.put(i,p.pixels((i & ~511) + ((i & 511) >> 1)))
                i += 1
            video.write(buf.array())
            val d = m.apu.dsp
            audio.write(d.pcm,0,d.samples*4)
          frame += 1
          if frame%1000 == 0 then println(f"frame=$frame pc=${m.cpu.pb | m.cpu.pc}%06x")
      println(f"${frame-skip} frames at ${m.clock}/${1364*m.lines}, pc=${m.cpu.pb | m.cpu.pc}%06x")
    finally
      video.close()
      audio.close()
