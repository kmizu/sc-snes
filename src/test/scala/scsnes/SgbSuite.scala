package scsnes

import java.nio.file.{Files,Path}
import java.time.{Clock,Instant,ZoneOffset}
import java.util.zip.{ZipEntry,ZipOutputStream}
import scala.util.Using

class SgbSuite extends munit.FunSuite:
  private def temp(body: Path => Unit): Unit =
    val dir = Files.createTempDirectory("sc-snes-sgb")
    try body(dir)
    finally Using.resource(Files.walk(dir))(_.sorted(java.util.Comparator.reverseOrder()).forEach(p => Files.delete(p)))

  private def rom(kind: Int = 0,size: Int = 0,banks: Int = 2): Array[Byte] =
    val bytes = Array.tabulate[Byte](banks*16384)(i => (i >> 14).toByte)
    bytes(0x147) = kind.toByte
    bytes(0x149) = size.toByte
    code(bytes,0x100,0x18,0xfe)
    bytes
  test("ICON_EN gates player palette and button choices independently until unlocked") {
    val data = rom()
    data(0x146) = 3
    data(0x14b) = 0x33
    val s = new SuperGameBoy(new GbMedia(data,builtinHost=true),false,new Spc())
    s.writeHost(0x6003,128)
    val link = s.gb.link
    def icons(bits: Int): Unit = link.host.packet(Array(0x71,bits).padTo(16,0),link)
    icons(1)
    s.selectPalette(SgbPalette.Green)
    assertEquals(s.palette,SgbPalette.Game)
    s.yAsB = true
    assertEquals(s.mapButtons(0x4080),0xc080)
    icons(2)
    s.selectPalette(SgbPalette.Gray)
    assertEquals(s.palette,SgbPalette.Gray)
    s.yAsB = false
    assert(s.yAsB)
    icons(0)
    s.yAsB = false
    assertEquals(s.mapButtons(0x4080),0x4080)
    icons(7)
    icons(0)
    assert(!s.controlsEnabled && !s.palettesEnabled)
  }

  test("Game Boy palette selection survives ICD2 startup and leaves external firmware alone") {
    for builtin <- Seq(false,true) do
      val s = new SuperGameBoy(new GbMedia(rom(),builtinHost=builtin),false)
      val p = new Ppu(false)
      p.palette(1) = 123
      s.selectPalette(SgbPalette.Green)
      s.writeHost(0x6003,128)
      s.present(p)
      assertEquals(p.palette(1),if builtin then 0x2b10 else 123)
      s.selectPalette(SgbPalette.Game)
      s.present(p)
      assertEquals(p.palette(1),if builtin then SgbHost.defaultColors(1) else 123)
  }

  private def code(bytes: Array[Byte],at: Int,data: Int*): Unit =
    data.iterator.map(_.toByte).copyToArray(bytes,at)

  test("SGB: SNES ROM -> ICD2 -> LCD tiles, auto-read joypad -> JOYP -> battery RAM") {
    temp { dir =>
      val bytes = rom(3,2)
      // Display a single black pixel in the upper left of the LCD. Sample both
      // button groups through JOYP and save them in the cartridge's first bank.
      code(bytes,0x100,0xc3,0x50,1)
      code(bytes,0x150,0xaf,0xe0,0x40,0x3e,10,0xea,0,0,0x3e,128,0xea,16,128,0x3e,1,0xea,0,0x98,
        0x3e,0x91,0xe0,0x40,0x3e,16,0xe0,0,0xf0,0,0xea,0,0xa0,0x3e,32,0xe0,0,0xf0,0,0xea,1,0xa0,0x18,0xec)
      val path = Files.write(dir.resolve("test.gb"),bytes)
      val c = Cartridge.load(path,dir)
      val m = new Machine(c)
      for i <- 1 to 36 do m.frame()
      assertEquals(c.ram.take(2).map(_ & 255).toList,List(0xdf,0xef))
      val p = m.ppu
      val changed = for y <- 0 until 224; x <- 0 until 256 if p.pixels(y*512+x) != p.pixels(0) yield (x,y)
      assertEquals(changed.toList,List((48,40)))
      val sgb = m.expansion.asInstanceOf[SuperGameBoy]
      for enabled <- Seq(true,false) do
        sgb.yAsB = enabled
        m.pads(0) = sgb.mapButtons(Buttons.mask(1))
        m.frame(false)
        m.frame(false)
        assertEquals(c.ram(0) & 255,if enabled then 0xdd else 0xdf)
      for i <- Seq(8,0,2,3,7,6,4,5) do
        m.pads(0) = Buttons.mask(i)
        m.frame(false)
        m.frame(false)
        val index = Seq(8,0,2,3,7,6,4,5).indexOf(i)
        assertEquals(c.ram(0) & 255,0xdf ^ ((1 << index) & 15))
        assertEquals(c.ram(1) & 255,0xef ^ ((1 << index) >> 4))
      c.save(dir)
      val zip = dir.resolve("game.zip")
      Using.resource(new ZipOutputStream(Files.newOutputStream(zip))) { out =>
        out.putNextEntry(new ZipEntry("a/game.SGB"))
        out.write(bytes)
      }
      val restored = Cartridge.load(zip,dir)
      restored.restore(dir)
      assertEquals(restored.ram.toList,c.ram.toList)
      assertEquals(restored.id,Cartridge.digest(bytes))
      assert(Files.readAllBytes(path).sameElements(bytes))
    }
  }

  test("ICD2 bit pulses, stop bit, mirrored data ports, four controllers and packet acknowledgement") {
    val b = new Icd2
    def send(bit: Int): Unit =
      b.joy(if bit == 0 then 32 else 16)
      b.joy(48)
    val bytes = Array.tabulate(16)(i => (i*97+27) & 255)
    for stop <- Seq(1,0) do
      b.joy(0)
      b.joy(48)
      for v <- bytes; bit <- 0 until 8 do send((v >> bit) & 1)
      assertEquals(b.read(0x6002),0)
      send(stop)
      assertEquals(b.read(0x67f2),1-stop)
    assertEquals(b.read(0x77ff),bytes.last)
    assertEquals(b.read(0x6002),1)
    for i <- bytes.indices do assertEquals(b.read(0x7000+i),bytes(i))
    assertEquals(b.read(0x6002),0)
    b.write(0x6003,0xb1)
    for i <- 0 until 4 do
      b.write(0x6004+i,0x10*i+15-i)
      assertEquals(b.buttons & 15,15-i)
      b.joy(32)
      assertEquals(b.buttons & 15,15-i)
      b.joy(48)
      assertEquals(b.buttons & 15,15-i)
      b.joy(16)
      assertEquals(b.buttons & 15,i)
      b.joy(48)
    assertEquals(b.buttons & 15,15)
  }

  test("ICD2 LCD bit planes, four rotating buffers, black padding and 512-byte wrap") {
    val b = new Icd2
    for y <- 0 until 32 do b.scanline(y,Array.tabulate(160)(x => (x+y/8) & 3))
    assertEquals(b.read(0x6000),32)
    for i <- 0 until 4 do
      b.write(0x6001,i)
      val pair = Seq(0x55,0xaa,0x55,0xaa)(i) -> Seq(0x33,0x66,0xcc,0x99)(i)
      for j <- 0 until 160 do assertEquals((b.read(0x7800),b.read(0x7fff)),pair)
      for j <- 320 until 512 do assertEquals(b.read(0x7800),255)
      assertEquals(b.read(0x7800),pair._1)
  }

  test("SGB header blocks, clock divider, reset and SGB2 external boot ROM") {
    val bytes = rom()
    for i <- 0x104 to 0x14f if i != 0x147 && i != 0x149 do bytes(i) = i.toByte
    val host = new SuperGameBoy(new GbMedia(bytes),false)
    host.writeHost(0x806003,129)
    host.run(5*70228)
    for n <- 0 until 6 do
      if n > 0 then host.run(5*4*70224)
      assertEquals(host.readHost(0x6002,false),1)
      assertEquals(host.readHost(0x7000,false),0xf1+n*2)
      val payload = Array.tabulate(14)(i => if n*14+i < 76 then bytes(0x104+n*14+i) & 255 else 0)
      assertEquals(host.readHost(0x7001,false),payload.sum & 255)
      for i <- payload.indices do assertEquals(host.readHost(0x7002+i,false),payload(i))
    val t = host.gb.clocks
    host.writeHost(0x6003,0)
    host.run(10000)
    assertEquals(host.gb.clocks,t)
    host.writeHost(0x6003,131)
    host.run(3600)
    assertEquals(host.gb.clocks,400L)
    temp { dir =>
      val boot = new Array[Byte](256)
      code(boot,0,0x3e,0x65,0xea,0,0xc0,0xc3,0xfe,0)
      code(boot,254,0xe0,0x50)
      Files.write(dir.resolve("SGB2.boot.rom"),boot)
      Files.write(dir.resolve("SGB2.sfc"),SgbBios.image().padTo(0x80000,0.toByte))
      val c = Cartridge.load(Files.write(dir.resolve("joy.gb"),bytes),dir)
      val m = new Machine(c)
      m.frame(false)
      val gb = m.expansion.asInstanceOf[SuperGameBoy].gb
      assertEquals(gb.read(0xc000),0x65)
      assertEquals(gb.read(0),0)
      assertEquals(gb.cpu.pc,256)
      assertEquals(c.hardware,"Super Game Boy 2")
    }
  }

  test("MBC1 bank modes, MBC2 nibble RAM and MBC5 ninth ROM bit") {
    val m = new GbMapper(new GbMedia(rom(3,3,64)))
    m.write(0x2000,0)
    m.write(0x4000,1)
    assertEquals(m.read(0x4000),33)
    assertEquals(m.read(0),0)
    m.write(0x6000,1)
    assertEquals(m.read(0),32)
    m.write(0,10)
    m.write(0xa000,45)
    m.write(0x6000,0)
    assertEquals(m.read(0xa000),0)
    m.write(0x6000,1)
    assertEquals(m.read(0xa000),45)
    val n = new GbMapper(new GbMedia(rom(6,0,4)))
    n.write(0x2100,2)
    assertEquals(n.read(0x4000),2)
    n.write(0,10)
    n.write(0xa001,0x4d)
    assertEquals(n.read(0xa201),0xfd)
    val bytes = rom(27,3,512)
    bytes(0x400000) = 0x7b
    val v = new GbMapper(new GbMedia(bytes))
    v.write(0x2000,0)
    assertEquals(v.read(0x4000),0)
    v.write(0x3000,1)
    assertEquals(v.read(0x4000),0x7b)
  }

  test("MBC3 RTC latching, elapsed time after reload, 512-day carry and halt") {
    def at(t: Long) = Clock.fixed(Instant.ofEpochSecond(t),ZoneOffset.UTC)
    val media = new GbMedia(rom(16,3),clock=at(100))
    val m = new GbMapper(media)
    m.write(0,10)
    for (v,i) <- List(59,59,23,255,1).zipWithIndex do
      m.write(0x4000,8+i)
      m.write(0xa000,v)
    assertEquals(m.read(0xa000),0)
    m.write(0x6000,0)
    m.write(0x6000,1)
    assertEquals(m.read(0xa000),1)
    val c = new GbRtc(at(102))
    c.restore(media.rtc.get.snapshot())
    assertEquals(c.latch().toList,List(1,0,0,0,128))
    c.update(4,64)
    val paused = new GbRtc(at(5000))
    paused.restore(c.snapshot())
    assertEquals(paused.latch().toList,List(1,0,0,0,64))
  }

  test("timer falling edges and reload conflicts, serial transfer and OAM DMA") {
    var sent = 0
    val g = new GameBoy(new GbMedia(rom()),new Icd2,v => sent = v)
    g.write(0xff05,255)
    g.write(0xff06,37)
    g.write(0xff07,5)
    g.cycle()
    g.cycle()
    g.write(0xff04,0)
    assertEquals(g.read(0xff05),0)
    g.cycle()
    g.write(0xff05,99)
    assertEquals(g.read(0xff05),37)
    g.write(0xff06,12)
    assertEquals(g.read(0xff05),12)
    assertEquals(g.read(0xff0f) & 4,4)
    g.write(0xff01,0x63)
    g.write(0xff02,0x81)
    for i <- 1 to 1024 do g.cycle()
    assertEquals(sent,0x63)
    assertEquals(g.read(0xff0f) & 8,8)
    g.write(0xff40,0)
    for i <- 0 until 160 do g.write(0xc000+i,i)
    g.write(0xff46,0xc0)
    g.cycle()
    assertEquals(g.read(0xfe00),0)
    for i <- 1 to 160 do
      g.cycle()
      assertEquals(g.read(0xfe00),255)
    g.cycle()
    for i <- 0 until 160 do assertEquals(g.read(0xfe00+i),i)
  }

  test("GB tone reaches only the selected SNES stereo output") {
    temp { dir =>
      val bytes = rom()
      code(bytes,256,0x3e,0x10,0xe0,0x25,0x3e,0xf0,0xe0,0x12,0x3e,0x85,0xe0,0x14,0x18,0xfe)
      val m = new Machine(Cartridge.load(Files.write(dir.resolve("tone.gb"),bytes),dir))
      for i <- 0 until 32 do m.frame(false)
      val dsp = m.apu.dsp
      def channel(offset: Int) = (0 until dsp.samples).map { i =>
        val a = i*4+offset
        (dsp.pcm(a) & 255) | (dsp.pcm(a+1).toInt << 8)
      }
      assert(channel(0).max-channel(0).min > 4000)
      assert(channel(2).forall(_ == 0))
    }
  }

  test("STOP wake consumes padding, EI defers a pending interrupt and RETI restores the PC") {
    val bytes = rom()
    code(bytes,0x100,0x10,0,0xfb,0x3e,0xa5,0x18,0xfe)
    code(bytes,0x40,0xd9)
    val link = new Icd2
    val gb = new GameBoy(new GbMedia(bytes),link)
    val cpu = gb.cpu
    gb.write(0xff00,16)
    cpu.step()
    cpu.step()
    assert(cpu.stopped)
    assertEquals(cpu.pc,0x101)
    link.write(0x6004,0xef)
    cpu.step()
    assert(!cpu.stopped)
    assertEquals(cpu.pc,0x102)
    gb.write(0xffff,1)
    gb.write(0xff0f,1)
    cpu.step()
    assert(!cpu.ime)
    cpu.step()
    assertEquals(cpu.r(7),0xa5)
    val start = gb.clocks
    cpu.step()
    assertEquals(gb.clocks-start,20L)
    assertEquals(cpu.pc,0x40)
    assertEquals(gb.pending,0)
    cpu.step()
    assertEquals(cpu.pc,0x105)
    assert(cpu.ime)
  }

  test("reject unsupported GB hardware explicitly") {
    val bytes = rom()
    bytes(0x143) = 0xc0.toByte
    intercept[IllegalArgumentException](new GbMedia(bytes))
    intercept[IllegalArgumentException](new GbMedia(rom(0x22)))
    intercept[IllegalArgumentException](new GbMedia(new Array[Byte](8192)))
  }
