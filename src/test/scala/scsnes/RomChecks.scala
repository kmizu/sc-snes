package scsnes

import java.nio.file.Path
import java.util.zip.CRC32

/** Inputs are downloaded only on an explicit build.ps1 -RomTests run. */
object RomChecks:
  private def machine(name: String) = new Machine(Cartridge.load(Path.of("target","rom-tests",name)))
  private def checksum(m: Machine): Long =
    val crc = new CRC32
    val p = m.ppu
    for y <- 0 until p.rows; x <- 0 until p.width do
      val rgb = p.pixels(y*512+x)
      crc.update(rgb >> 16); crc.update(rgb >> 8); crc.update(rgb)
    crc.getValue

  def main(args: Array[String]): Unit =
    for (file,last) <- Seq("cputest/cputest-full.sfc" -> "0649","cputest/cputest-basic.sfc" -> "0452","spctest/spctest.sfc" -> "0557") do
      val m = machine(file)
      for _ <- 1 to 220 do m.frame(false)
      def text(start: Int,length: Int) = m.ppu.vram.slice(start,start+length).map(n => (n & 255).toChar).mkString
      val result = text(0x32,7)
      val test = text(0x6e,4)
      println(s"$file $result $test")
      require(result == "Success" && test == last)
    for (name,end) <- Seq("gothicvania.sfc" -> 560,"srs.zip" -> 790) do
      val m = machine(name)
      var sound = false
      var title = 0L
      for n <- 0 until end do
        m.pads(0) =
          if n >= 380 && n < 392 then 0x1000
          else if name == "srs.zip" && n >= 530 && n < 538 then 0x1000
          else if name == "srs.zip" && n >= 650 then (if n >= 691 && n < 710 then 0x8100 else 0x0100)
          else 0
        m.frame()
        if n == 359 then title = checksum(m)
        // The shorter IPL polling loop reaches the previous gameplay
        // baseline one frame earlier. Check both consecutive frames.
        if name == "gothicvania.sfc" && n == 558 then
          require(checksum(m) == 0x6bd02b0dL,"gothicvania frame 559")
        if !sound then sound = m.apu.dsp.pcm.take(m.apu.dsp.samples*4).exists(_ != 0)
      val playing = checksum(m)
      println(f"$name title=$title%08x play=$playing%08x sound=$sound")
      // Baselines captured from inspected title and in-game frames, not hardware hashes.
      val expected = if name == "srs.zip" then (0xd2a9f1feL,0x664605f8L) else (0xd91482abL,0xc562b98dL)
      require((title,playing) == expected && sound && !m.cpu.stopped)
