package scsnes

import java.nio.file.{Files,Path}

/** Drive NovaSquirrel's 2026-06-22 Turbo File Manager through pad 1.
  * All destructive operations target a fresh, isolated virtual device.
  */
object TurboFileChecks:
  private class Session(path: Path,bank: Int):
    val m = new Machine(Cartridge.load(Path.of("target/rom-tests/hardware/turbo-file-manager.sfc")))
    val twin = new TurboFileTwin(Some(path))
    twin.select(bank)
    m.ports(1).storage = twin
    m.ports(1).kind = DeviceKind.TurboFile
    def frames(n: Int): Unit =
      for i <- 1 to n do m.frame(i == n)
      require(!m.cpu.stopped)
    def press(mask: Int,duration: Int = 5): Unit =
      m.pads(0) = mask
      frames(duration)
      m.pads(0) = 0
      frames(45)
    def screen(expected: Int,label: String): Unit =
      val actual = java.util.Arrays.hashCode(m.ppu.pixels)
      require(actual == expected,f"$label screen $actual%08x expected $expected%08x")
    frames(110)
    screen(if bank == 0 then 0x528121d8 else 0x1048504b,"device identification")

  def main(args: Array[String]): Unit =
    val dir = Files.createTempDirectory("sc-snes-manager")
    val path = dir.resolve("isolated.sav")
    try
      val stf = new Session(path,0)
      stf.press(0x80)
      stf.screen(0xc6f5a8df,"unformatted STF prompt")
      stf.press(0x400)
      stf.press(0x80)
      stf.frames(90)
      stf.twin.save()
      val image = Files.readAllBytes(path)
      require(image.length == 163840 && new String(image,4092,4,"US-ASCII") == "FAT0")
      require(image.take(124*4).forall(_ == -1) && image.drop(131072).forall(_ == -1))
      val restored = new Session(path,0)
      restored.press(0x80)
      restored.screen(0x452225a8,"STF file browser, 124 KiB free")

      val tf = new Session(path,1)
      tf.press(0x800)
      tf.press(0x800)
      tf.press(0x80)
      tf.press(0x400)
      tf.press(0x80,120)
      tf.screen(0x3d306b31,"TFII format confirmation")
      tf.twin.save()
      val formatted = Files.readAllBytes(path)
      require(java.util.Arrays.equals(image,0,131072,formatted,0,131072))
      require(formatted.slice(131073,139264).forall(_ == 0) && formatted.drop(139264).forall(_ == -1))

      // TFII's first byte is reserved. The manager copies the next 8191
      // bytes to $7f0000. Place a known sequence outside the directory.
      java.util.Arrays.fill(formatted,139264,147456,0.toByte)
      for i <- 0 until 256 do formatted(139264+500+i) = i.toByte
      Files.write(path,formatted)
      val second = new Session(path,2)
      second.press(0x80)
      second.frames(100)
      second.screen(0x91081cdd,"TFII file browser, 8191 bytes free")
      for i <- 0 until 256 do require((second.m.wram(65536+499+i)&255) == i,s"TFII byte $i")
      println("Turbo File Manager: STF format and reload, TFII format, bank isolation and 256-byte read OK")
    finally
      Files.deleteIfExists(path)
      Files.deleteIfExists(dir)
