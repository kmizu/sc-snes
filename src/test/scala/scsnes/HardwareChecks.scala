package scsnes

import java.nio.file.Path

/** Brad Smith's SNES_stuff. WRAM checks use the published tests' zero page
  * layouts. Image hashes detect drift in previously inspected demo frames. */
object HardwareChecks:
  def main(args: Array[String]): Unit =
    def load(name: String) = new Machine(Cartridge.load(Path.of("target/rom-tests/hardware",name+".sfc")))
    def step(m: Machine,n: Int): Unit =
      for _ <- 1 to n do m.frame()
      require(!m.cpu.stopped)
    def bytes(m: Machine,at: Int,n: Int): String =
      java.util.HexFormat.of.formatHex(m.wram,at,at+n)

    // Use BeagleSatella's register editor as an ordinary cartridge with
    // the receiver attached. B only edits a cached bit, Y writes and X
    // reloads the hardware value. Verify both on-screen columns and ports.
    val bs = load("BeagleSatellaTest")
    bs.connectReceiver(true)
    step(bs,100)
    def press(button: Int): Unit =
      bs.pads(0) = button
      step(bs,6)
      bs.pads(0) = 0
      step(bs,15)
    def checkChannels(left: Int,right: Int): Unit =
      for (at,value) <- List(0xa5 -> left,0xb4 -> right); bit <- 0 until 8 do
        require((bs.ppu.vram(at+bit)&255) == 0x26+((value >> (7-bit))&1),"BeagleSatella channel display")
    press(0x1000) // leave help
    checkChannels(0,0)
    press(0x8000)
    checkChannels(128,0)
    require(bs.read(0x2188) == 0)
    press(0x4000)
    require(bs.read(0x2188) == 128 && bs.read(0x218e) == 0)
    press(0x8000)
    checkChannels(0,0)
    press(0x40)
    checkChannels(128,0)
    press(0x100) // second stream
    press(0x10)  // next bit
    press(0x8000)
    press(0x4000)
    require(bs.read(0x2188) == 128 && bs.read(0x218e) == 64)
    press(0x2000) // reload all
    checkChannels(128,64)
    println("BeagleSatella register editor: both channels written and read back")

    for name <- Seq("ctrltest","ctrltest_auto","ctrltest_simple") do
      val m = load(name)
      m.ports(1).kind = DeviceKind.Multitap
      step(m,140)
      m.pads(0) = 0x81a0; m.pads(1) = 0x4080; m.pads(2) = 0x2220
      step(m,40)
      val expected = if name == "ctrltest" then "81a0ff0000004080ff2220ff" else "a081804000002022"
      val actual = bytes(m,3,expected.length/2)
      require(actual == expected,s"$name $actual")
      println(s"$name $actual")

    for port <- 0 to 1 do
      val m = load("mset")
      val mouse = m.ports(port)
      mouse.kind = DeviceKind.Mouse
      step(m,140)
      require(m.wram(23) == port,"mset failed to detect mouse")
      mouse.left = true
      for _ <- 1 to 20 do
        mouse.move(2,-3)
        m.frame()
      val report = bytes(m,24,5)
      require((m.wram(25) & 0xcf) == 0x41 && bytes(m,26,3) == "8302ff",report)
      val sensitivity = (m.wram(25) >> 4) & 3
      mouse.left = false
      mouse.right = true
      step(m,12)
      require(((m.wram(25) >> 4) & 3) == (sensitivity+1)%3,"mset sensitivity")
      println(s"mset port ${port+1} $report")

    for (name,hash) <- Seq("colourmath" -> 0xd18390fd,"dizworld" -> 0x2bf2232d,
      "elasticity" -> 0xe5f093f0,"extbgtest" -> 0x7772599b,"palcycle" -> 0xab6a364f,
      "smalltext" -> 0xe0751532,"twoship" -> 0x0ae75424) do
      val m = load(name)
      step(m,140)
      val p = m.ppu
      val code = java.util.Arrays.hashCode(p.pixels)
      println(f"$name ${p.width}x${p.rows} $code%08x")
      if name == "smalltext" then require(p.width == 512 && p.rows == 478)
      require(code == hash,name)
      m.pads(0) = 0x81a0
      step(m,40)
      require(java.util.Arrays.hashCode(p.pixels) != hash,name+" frozen")

    for name <- Seq("multest_mul16","multest_div16") do
      val m = load(name)
      step(m,100)
      def progress = (m.wram(19) & 255) | ((m.wram(20) & 255) << 8)
      val before = progress
      step(m,100)
      require(before > 0 && progress > before,name)
      println(s"$name progressed to $progress (bounded run)")
    val ipl = load("iplfast")
    step(ipl,180)
    require(ipl.wram(4) > ipl.wram(6) && ipl.wram(6) > 0,"Expected accelerated upload to finish faster")
    println(s"IPL ${ipl.wram(4) & 255}, fast loader ${ipl.wram(6) & 255} frames")
    val noise = load("noise31")
    step(noise,140)
    val dsp = noise.apu.dsp
    require(dsp.pcm.take(dsp.samples*4).distinct.length > 8,"noise31 silent")
    println("noise31 PCM OK")
