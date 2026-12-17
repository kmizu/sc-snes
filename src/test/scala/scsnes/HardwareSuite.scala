package scsnes

import java.nio.file.Files
import java.util.prefs.Preferences
import com.sun.jna.Pointer

trait VirtualSdl extends Sdl:
  def SDL_JoystickIsVirtual(index: Int): Int
  def SDL_JoystickAttachVirtual(kind: Int,axes: Int,buttons: Int,hats: Int): Int
  def SDL_JoystickDetachVirtual(index: Int): Int
  def SDL_JoystickSetVirtualButton(joy: Pointer,i: Int,state: Byte): Int
  def SDL_JoystickSetVirtualAxis(joy: Pointer,i: Int,state: Short): Int
  def SDL_JoystickSetVirtualHat(joy: Pointer,i: Int,state: Byte): Int

class HardwareSuite extends munit.FunSuite:
  def rom(hi: Boolean = false, pal: Boolean = false): Array[Byte] =
    val b = new Array[Byte](65536)
    val h = if hi then 0xffc0 else 0x7fc0
    b(h+21) = (if hi then 33 else 32).toByte
    b(h+22) = 2
    b(h+23) = 6
    b(h+24) = 3
    b(h+25) = (if pal then 2 else 1).toByte
    b(h+61) = 0x80.toByte
    Array(0x78,0x18,0xfb,0xc2,0x30,0xa9,0x42,0x12,0x8d,0,0,0xdb).zipWithIndex.foreach {
      (op,i) => b(h-0x7fc0+i) = op.toByte
    }
    b

  test("LoROM/HiROM reset, native widths, header removal and SRAM persistence") {
    for hi <- Seq(true,false) do
      val cart = Cartridge.parse(new Array[Byte](512) ++ rom(hi))
      assertEquals(cart.mapping, if hi then Mapping.HiROM else Mapping.LoROM)
      val machine = new Machine(cart)
      machine.frame()
      assert(machine.cpu.stopped)
      assertEquals(machine.read(0x7e0001),0x12)
      val addr = if hi then 0x206012 else 0x700012
      machine.write(addr,99)
      val dir = Files.createTempDirectory("scsnes")
      try
        cart.save(dir)
        val restored = Cartridge.parse(rom(hi))
        restored.restore(dir)
        assertEquals(new Machine(restored).read(addr),99)
      finally
        Files.deleteIfExists(dir.resolve(cart.id+".srm"))
        Files.delete(dir)
  }
  test("reject malformed / blank dumps") {
    intercept[IllegalArgumentException](Cartridge.parse(Array.emptyByteArray))
    intercept[IllegalArgumentException](Cartridge.parse(Array.fill[Byte](32768)(-1)))
  }
  test("DMA mode 1 streams little endian VRAM words and updates the source") {
    val m = new Machine(Cartridge.parse(rom()))
    m.write(0x2115,128)
    Seq(1,24,0,2,126,4,0).zipWithIndex.foreach((v,i) => m.write(0x4300+i,v))
    (0 until 4).foreach(i => m.write(0x200+i,i+1))
    m.write(0x420b,1)
    assertEquals(m.ppu.vram.take(2).toList,List(0x0201,0x0403))
    assertEquals(m.read(0x4302),4)
    assertEquals(m.read(0x4305),0)
  }
  test("PAL clock, joypad shift order, auto-read and opposing directions") {
    val m = new Machine(Cartridge.parse(rom(pal=true)))
    assertEquals(m.lines,312)
    m.pads(0) = 0x8420
    m.pads(1) = 0x1050
    m.write(0x4016,1)
    m.write(0x4016,0)
    assertEquals((1 to 16).foldLeft(0)((v,_) => 2*v+(m.read(0x4016)&1)),0x8420)
    assertEquals(m.read(0x4016)&1,1)
    m.write(0x4200,1)
    m.frame()
    assertEquals(m.read(0x421b),16)
    assertEquals(m.read(0x421a),80)
    assertEquals(Buttons.clean(0xfff0),0xf0f0)
    assert(m.apu.dsp.samples >= 639 && m.apu.dsp.samples <= 641)
  }
  test("PPU planar decoding, palette, clipping and brightness") {
    val p = new Ppu(false)
    p.write(0,15); p.write(44,1); p.write(11,1)
    p.vram(4097) = 128
    p.palette(1) = 31
    p.draw(0)
    assertEquals(p.pixels(0),0xffff0000)
    assertEquals(p.pixels(1),0xff000000)
    p.write(35,2); p.write(46,1)
    p.draw(0)
    assertEquals(p.pixels(0),0xff000000)
  }
  test("SDL virtual USB-style joystick: press, axis, hat, remap, second port, detach") {
    val sdl = com.sun.jna.Native.load(java.nio.file.Path.of("native/SDL2.dll").toAbsolutePath.toString,classOf[VirtualSdl])
    val pref = Preferences.userRoot().node("sc-snes-tests/"+java.util.UUID.randomUUID())
    val pads = new Pads(sdl,pref,i => sdl.SDL_JoystickIsVirtual(i) != 0)
    val first = sdl.SDL_JoystickAttachVirtual(0,2,12,1)
    val second = sdl.SDL_JoystickAttachVirtual(0,2,12,1)
    try
      assert(first >= 0 && second >= 0)
      pads.poll()
      val one = pads.device(0).get
      val two = pads.device(1).get
      sdl.SDL_JoystickSetVirtualButton(one.joy,1,1)
      sdl.SDL_JoystickSetVirtualAxis(one.joy,0,-30000)
      sdl.SDL_JoystickSetVirtualHat(two.joy,0,1)
      pads.poll()
      assertEquals(one.mask,0x8200)
      assertEquals(two.mask,0x0800)
      one.bind(8,10)
      sdl.SDL_JoystickSetVirtualButton(one.joy,1,0)
      sdl.SDL_JoystickSetVirtualButton(one.joy,10,1)
      pads.poll()
      assertEquals(one.mask,0x0280)
      sdl.SDL_JoystickDetachVirtual(second)
      pads.poll()
      assert(pads.device(1).isEmpty)
    finally
      if sdl.SDL_NumJoysticks() > second then sdl.SDL_JoystickDetachVirtual(second)
      sdl.SDL_JoystickDetachVirtual(first)
      pads.close()
      pref.removeNode()
  }
  private def board(mode: Int,kind: Int): Machine =
    val bytes = rom()
    bytes(0x7fd5) = mode.toByte
    bytes(0x7fd6) = kind.toByte
    new Machine(Cartridge.parse(bytes))

  test("SA-1 reset vector, shared IRAM permissions, IRQ and acknowledgement") {
    val m = board(0x23,0x35)
    val sa = m.expansion.asInstanceOf[Sa1]
    m.write(0x3000,123)
    assertEquals(sa.read(0),0)
    m.write(0x2229,1)
    // LDA #$85, STA $2209, STP
    Seq(0xa9,0x85,0x8d,0x09,0x22,0xdb).zipWithIndex.foreach((v,i) => m.write(0x3020+i,v))
    m.write(0x2201,128)
    m.write(0x2203,32)
    m.write(0x2204,0)
    sa.run(100)
    assert(!sa.irq)
    m.write(0x2200,0)
    sa.run(100)
    assert(sa.irq && sa.cpu.stopped)
    assertEquals(m.read(0x2300),0x85)
    m.write(0x2202,128)
    assert(!sa.irq)
    assertEquals(m.read(0x2300),5)
  }
  test("SA-1 signed arithmetic, packed pixels, DMA and bitstream") {
    val m = board(0x23,0x35)
    val s = m.expansion.asInstanceOf[Sa1]
    def set(base: Int,bytes: Int*): Unit = bytes.zipWithIndex.foreach((v,i) => s.write(base+i,v))
    def result = (0 to 3).map(i => s.read(0x2306+i) << (8*i)).reduce(_ | _)
    set(0x2250,0,0xf9,255,3,0)
    assertEquals(result,-21)
    set(0x2250,1,0xf9,255,3,0)
    assertEquals(result,0x0002fffd)
    s.write(0x2227,128)
    set(0x600000,1,2,3,4)
    assertEquals(m.read(0x400000),0x21)
    s.write(0x223f,128)
    assertEquals(s.read(0x600002),2)
    set(0x2238,2,0)
    set(0x2230,0x81,0,0,0,0x40,0,0)
    assertEquals(m.read(0x3001),0x43)
    assertEquals(s.read(0x2301) & 32,32)
    set(0x2258,0x84,0,0,0)
    assertEquals(s.read(0x230c),0x21)
    assertEquals(s.read(0x230d),0x43)
    assertEquals(s.read(0x230c),0x32)
  }
  test("Super FX injected cache, branch delay slot and STOP interrupt") {
    val m = board(0x20,0x13)
    // IBT R0,#5; BRA +3; INC R0 in the delay slot; skip two increments; STOP
    Seq(0xa0,5,5,3,0xd0,0xd0,0xd0,0).padTo(16,0).zipWithIndex.foreach((v,i) => m.write(0x3100+i,v))
    m.write(0x301f,0)
    m.expansion.run(128)
    assertEquals(m.read(0x3000),6)
    assertEquals(m.read(0x3030) & 32,0)
    assert(m.expansion.irq)
    assertEquals(m.read(0x3031) & 128,128)
    assert(!m.expansion.irq)
  }
  test("DSP-1 little endian ports, multiplication, distance and raster streaming") {
    val m = board(0x20,3)
    val port = 0x208000
    def send(op: Int,args: Int*): Unit =
      m.write(port,op)
      args.foreach(v => { m.write(port,v); m.write(port,v >> 8) })
    def word = m.read(port) | (m.read(port) << 8)
    send(0,-16384,16384)
    assertEquals(word,0xe000)
    send(40,3,4,12)
    assertEquals(word,13)
    send(2,0,0,256,0,128,0,0)
    for _ <- 0 to 3 do word
    send(10,0)
    for _ <- 1 to 2 do assertEquals(List.fill(4)(word),List(512,0,0,512))
    m.write(port,128)
    assertEquals(m.read(0x20c000),0x84)
    assert(!board(0x20,5).cart.supported)
  }
  test("DMA A bus cannot indirectly advance VRAM by reading $2139") {
    val m = new Machine(Cartridge.parse(rom()))
    m.ppu.vram(0) = 0x12ab
    m.write(0x2116,0)
    m.write(0x2117,0)
    Seq(0,24,0x39,0x21,0,1,0).zipWithIndex.foreach((v,i) => m.write(0x4300+i,v))
    m.write(0x420b,1)
    assertEquals(m.ppu.vram(0),0x1200)
  }
  test("Two multitaps multiplex independent pairs on both data lines") {
    val m = new Machine(Cartridge.parse(rom()))
    for port <- m.ports do port.kind = DeviceKind.Multitap
    for i <- 0 until 8 do m.pads(i) = 0x8000 >> i
    m.write(0x4016,1)
    assertEquals(m.read(0x4017) & 3,2)
    m.write(0x4016,0)
    m.write(0x4200,1)
    m.frame(false)
    assertEquals((0 until 4).map(i => m.read(0x4219+2*i)).toList,List(128,64,4,32))
    m.write(0x4201,0)
    def pair(port: Int) = (0 until 16).map(_ => m.read(port) & 3).take(8).toList
    assertEquals(pair(0x4016),List(0,0,0,0,0,0,1,2))
    assertEquals(pair(0x4017),List(0,0,0,1,2,0,0,0))
  }
  test("Auto polling preserves the mouse motion word. Strobe clocks change sensitivity") {
    val m = new Machine(Cartridge.parse(rom()))
    val mouse = m.ports(0)
    mouse.kind = DeviceKind.Mouse
    mouse.right = true
    mouse.move(-128,23)
    m.write(0x4200,1)
    m.frame(false)
    assertEquals(m.read(0x4218),0x81)
    def word = (1 to 16).foldLeft(0)((v,_) => (v<<1) | (m.read(0x4016)&1))
    assertEquals(word,0x17ff)
    assertEquals(word,65535)
    for speed <- List(1,2,0) do
      m.write(0x4016,1)
      m.read(0x4016)
      m.write(0x4016,0)
      assertEquals(word,0x81 | (speed << 4))
  }
  test("Super Scope fire edge, turbo, offscreen and WRIO beam latch") {
    val m = new Machine(Cartridge.parse(rom()))
    val gun = m.ports(1)
    gun.kind = DeviceKind.Scope
    gun.x = 221; gun.y = 75; gun.left = true
    m.write(0x4200,1)
    m.frame(false)
    assertEquals(m.read(0x421b),128)
    assertEquals(m.read(0x421a),255)
    assertEquals(m.read(0x213c),5)
    assertEquals(m.read(0x213c) & 1,1)
    assertEquals(m.read(0x213d),76)
    assertEquals(m.read(0x213f) & 64,64)
    m.frame(false)
    assertEquals(m.read(0x421b),0)
    gun.turbo = true; gun.x = -1
    m.frame(false)
    assertEquals(m.read(0x421b),0xa2)
    assertEquals(m.read(0x213f) & 64,0)
  }
  test("Justifier signature and alternating gun selection") {
    val m = new Machine(Cartridge.parse(rom()))
    val gun = m.ports(1)
    gun.kind = DeviceKind.Justifier
    gun.left = true
    def read =
      m.write(0x4016,1); m.write(0x4016,0)
      (1 to 32).foldLeft(0)((v,_) => (v<<1) | (m.read(0x4017)&1))
    assertEquals(read,0x000e5588)
    assertEquals(read,0x000e5580)
  }
  test("OBJ fetch keeps 34 visible slivers in reverse OAM order and counts X=-256") {
    val p = new Ppu(false)
    p.write(0,15); p.write(44,16); p.write(1,3 << 5)
    for i <- 0 until 128 do p.oam(i*4+1) = 100
    for i <- 0 until 18 do
      p.oam(i*4) = if i == 0 then 0 else 48
      p.oam(i*4+1) = 0
    p.vram(0) = 255; p.vram(16) = 255; p.palette(129) = 31
    p.draw(0)
    assertEquals(p.read(62,0,0,0) & 192,128)
    assertEquals(p.pixels(0),0xff000000)
    assertEquals(p.pixels(48),0xffff0000)
    p.beginFrame()
    p.oam(17*4) = 255
    p.draw(0)
    assertEquals(p.pixels(0),0xffff0000)
    assertEquals(p.pixels(8),0xff000000)
    p.beginFrame()
    for i <- 0 until 33 do
      p.oam(i*4+1) = 0
      p.oam(i*4) = 0
      p.oam(512+i/4) = 0x55
    p.draw(0,false)
    assertEquals(p.read(62,0,0,0) & 192,192)
  }
