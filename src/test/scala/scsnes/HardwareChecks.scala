package scsnes

import java.nio.file.Path
import java.time.{Clock,Instant,ZoneId,ZoneOffset}

/** Public hardware and Satellaview diagnostics. WRAM and VRAM offsets
  * follow the test programs. Image hashes are inspected regression frames. */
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

    // Boot the public BS Memory image without a BIOS. Its default selection
    // is Exit to town. Move up once, then toggle the time display with A.
    val pack = Cartridge.load(Path.of("target/rom-tests/hardware/bs-demo-mpack.bs"),
      Path.of("target/rom-tests/hardware/no-firmware"))
    require(pack.bs.exists(_.direct.contains(Mapping.LoROM)))
    var now = Instant.parse("2000-02-29T14:59:59Z")
    val source = new Clock:
      override def getZone: ZoneId = ZoneOffset.ofHours(9)
      override def withZone(zone: ZoneId): Clock = Clock.fixed(now,zone)
      override def instant(): Instant = now
    val demo = new Machine(pack,source)
    def action(key: Int): Unit =
      demo.pads(0) = key
      step(demo,6)
      demo.pads(0) = 0
      step(demo,24)
    def displayed(): String =
      val tiles = demo.ppu.vram
      val symbols = "0123456789:/"
      (0 until 14).map { i =>
        val top = tiles(0x7e2d+i)&255
        if i == 5 then ' '
        else if top >= 0xe0 && top <= 0xeb && (tiles(0x7e4d+i)&255) == top+16 then symbols(top-0xe0)
        else '?'
      }.mkString
    step(demo,240)
    action(0x800)
    action(0x80)
    require(displayed() == "02/29 23:59:59",displayed())
    val before = demo.ppu.pixels.clone()
    now = now.plusSeconds(1)
    step(demo,60)
    require(displayed() == "03/01 00:00:00",displayed())
    // The train and water animate even when the clock is frozen. Count
    // changes inside the date and time glyphs only.
    val changed = (136 until 152).map { y =>
      (104 until 216).count { x =>
        val at = y*512+x
        before(at) != demo.ppu.pixels(at)
      }
    }.sum
    require(changed == 207,s"BS demo clock changed $changed pixels")
    action(0x80)
    require(displayed().contains('?'),"BS time still visible")
    println("BS Memory demo: leap day, time rollover and menu input OK")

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
      for click <- 1 to 3 do
        mouse.right = true
        step(m,12)
        val level = (sensitivity+click)%3
        require(((m.wram(25) >> 4) & 3) == level,"mset sensitivity")
        mouse.right = false
        for _ <- 1 to 6 do
          mouse.move(7,-4)
          m.frame()
        val expected = Seq("8407ff","8815ff","8c1cff")(level)
        val motion = bytes(m,26,3)
        require(motion == expected,s"mset port ${port+1} level $level: $motion != $expected")
        step(m,4)
        require(bytes(m,26,3) == "8000ff","mset stationary direction")
        println(s"mset port ${port+1} level $level $motion")

    for (name,hash) <- Seq("colourmath" -> 0xd18390fd,"dizworld" -> 0x2bf2232d,
      "elasticity" -> 0xe5f093f0,"extbgtest" -> 0x7772599b,"palcycle" -> 0xab6a364f,
      "smalltext" -> 0x04b59316,"twoship" -> 0x0ae75424) do
      val m = load(name)
      step(m,140)
      val p = m.ppu
      val code = java.util.Arrays.hashCode(p.pixels)
      println(f"$name ${p.width}x${p.rows} $code%08x")
      if name == "smalltext" then
        require(p.width == 512 && p.rows == 478)
        // Reconstruct the original 512x512 text image from the pinned ROM's
        // text.nmt and text.chr, independently of PPU state and DMA.
        // The first visible scanline (V=1) shows source rows 2 and 3.
        val rom = m.cart.rom
        val gray = Array(0xff000000,0xffffffff,0xff7b7b7b)
        for y <- 2 until 480; x <- 0 until 512 do
          val entry = 0x24000 + 2*((y/8)*32+x/16)
          val tile = (rom(entry) & 255) | ((rom(entry+1) & 3) << 8)
          val offset = 0x20000 + (tile+x%16/8)*16 + 2*(y%8)
          val bit = 7-x%8
          val index = ((rom(offset) >> bit) & 1) | (((rom(offset+1) >> bit) & 1) << 1)
          require(p.pixels((y-2)*512+x) == gray(index),s"smalltext source pixel ($x,$y)")
      require(code == hash,name)
      m.pads(0) = 0x81a0
      step(m,40)
      require(java.util.Arrays.hashCode(p.pixels) != hash,name+" frozen")

    for name <- Seq("multest_mul16","multest_div16") do
      val m = load(name)
      // multest.s advances test_count only after all 65536 values of B
      // agree with its software reference. A advances by 5081 modulo
      // 65536, so batch 14 is the first to use a wrapped value of A.
      def word(at: Int) = (m.wram(at) & 255) | ((m.wram(at+1) & 255) << 8)
      val batches = 14
      for batch <- 1 to batches do
        var frames = 0
        while word(11) == batch-1 && frames < 1200 && !m.cpu.stopped do
          m.frame(false)
          frames += 1
        require(word(11) == batch && word(15) == ((5081*batch) & 65535) && !m.cpu.stopped,
          s"$name batch $batch: completed=${word(11)} A=${word(15)} B=${word(19)} frames=$frames")
      println(s"$name ${batches*65536} comparisons passed ($batches batches, bounded run)")
    val ipl = load("iplfast")
    step(ipl,180)
    require(ipl.wram(4) > ipl.wram(6) && ipl.wram(6) > 0,"Expected accelerated upload to finish faster")
    println(s"IPL ${ipl.wram(4) & 255}, fast loader ${ipl.wram(6) & 255} frames")
    val noise = load("noise31")
    step(noise,140)
    val dsp = noise.apu.dsp
    require(dsp.pcm.take(dsp.samples*4).distinct.length > 8,"noise31 silent")
    println("noise31 PCM OK")
