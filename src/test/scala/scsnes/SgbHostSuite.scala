package scsnes

import java.nio.file.Files

class SgbHostSuite extends munit.FunSuite:
  private class Screen(sound: SgbSound = null,wram: Array[Byte] = null):
    val link = new Icd2
    val host = new SgbHost(sound,wram)
    link.host = host
    val p = new Ppu(false)
    p.write(0,15)
    p.write(5,1)
    p.write(9,0x20)
    p.write(11,3)
    p.write(18,255)
    p.write(18,3)
    // Fill the LCD window with shade 1.
    java.util.Arrays.fill(p.vram,8,2888,255)
    def update(): Unit = host.present(p)
    def attr(x: Int,y: Int): Int = (p.vram(0x2000+(y+5)*32+6+x) >> 10) & 3
    def rgb(x: Int,y: Int): Int =
      p.draw(y)
      p.pixels(y*512+x) & 0xffffff
    def send(id: Int,body: Int*): Unit =
      val count = (body.size+16)/16
      val data = ((id*8+count) +: body).padTo(count*16,0)
      for group <- data.grouped(16) do
        link.joy(0)
        link.joy(48)
        for b <- group; bit <- 0 until 8 do
          link.joy(if ((b >> bit) & 1) == 0 then 32 else 16)
          link.joy(48)
        link.joy(32)
        link.joy(48)
      update()
    // Encode bytes as the GB LCD would send them, MSB at the left of a tile.
    def lcd(data: Array[Int],start: Int = 0): Unit =
      val line = new Array[Int](160)
      for y <- start until 144 do
        for x <- line.indices do
          val off = 320*(y/8)+16*(x/8)+2*(y%8)
          val shift = 7-(x%8)
          line(x) = if off >= data.length then 0 else
            ((data(off) >> shift) & 1) | (((data(off+1) >> shift) & 1) << 1)
        link.scanline(y,line)
      update()

  test("Retail OBJ_TRN leaves the LCD, OAM and following commands intact"):
    val s = new Screen
    s.send(0,0,0,31,0)
    s.p.oam(0) = 77
    val before = s.p.oam.clone()
    s.send(24,1)
    s.lcd(Array.fill(5760)(255))
    assert(s.p.oam.sameElements(before))
    assertEquals(s.rgb(48,183),0xff0000)
    s.send(0,0,0,224,3)
    assertEquals(s.rgb(48,183),0x00ff00)

  test("PAL_PRI yields on the next color or attribute packet, never on masks or priority alone"):
    for id <- (0 to 7) ++ Seq(10,22) do
      val s = new Screen
      s.host.playerPalette = SgbPalette.Gray
      s.send(0,0,0,31,0)
      s.send(5,1,0x60)
      for bank <- 0 until 4 do assertEquals(s.p.palette(4*bank+1),0x56b5)
      s.send(25,1)
      s.send(23,3)
      s.send(23,0)
      assertEquals(s.host.playerPalette,SgbPalette.Gray)
      s.send(id,0)
      assertEquals(s.host.playerPalette,SgbPalette.Game)
      if id == 5 then assertEquals(s.p.palette(1),31)

  test("PAL_PRI can return priority to the player without losing game colors"):
    val s = new Screen
    s.send(25,1)
    s.host.playerPalette = SgbPalette.Amber
    s.send(25,0)
    s.send(0,0,0,31,0)
    assertEquals(s.p.palette(1),0x1aff)
    s.host.playerPalette = SgbPalette.Game
    s.update()
    assertEquals(s.rgb(48,40),0xff0000)

  test("SGB palette pairs share the backdrop and address independent BG3 tiles"):
    val s = new Screen
    s.send(0,0,128,31,0,0,0,0,0,224,3,0,0,0,0)
    s.send(1,255,255,0,124,0,0,0,0,31,124,0,0,0,0)
    s.send(7,0,0,4,0,0,0x1b)
    for (color,n) <- Seq(0xff0000,0x00ff00,0x0000ff,0xff00ff).zipWithIndex do
      assertEquals(s.rgb(48+n*8,40),color)
      assertEquals(s.p.palette(n*4),32767)
    s.send(2,0,0,1,0,0,0,0,0,4,0,0,0,0,0)
    s.send(3,0,0,2,0,0,0,0,0,3,0,0,0,0,0)
    assertEquals((0 until 4).map(i => s.p.palette(i*4+1)).toList,List(1,2,3,4))

  test("Multi-packet blocks, lines, division and two-bit attribute streams"):
    val s = new Screen
    s.send(4,3,7,0x39,3,3,10,10,1,2,12,12,14,14,4,0x30,1,1,18,16)
    assertEquals(s.attr(4,4),1)
    assertEquals(s.attr(3,4),2)
    assertEquals(s.attr(12,12),2)
    assertEquals(s.attr(19,17),3)
    s.send(5,2,0x80+32+4,64+8)
    assertEquals(s.attr(0,4),1)
    assertEquals(s.attr(8,4),2)
    for vertical <- Seq(false,true) do
      s.send(6,0x36+(if vertical then 64 else 0),7)
      assertEquals(s.attr(0,0),1)
      assertEquals(s.attr(19,17),2)
      assertEquals(s.attr(if vertical then 9 else 7,if vertical then 7 else 9),3)
    s.send(7,19,17,4,0,1,0x39)
    assertEquals(s.attr(19,17),0)
    assertEquals(s.attr(0,0),3)
    assertEquals(s.attr(0,1),2)
    assertEquals(s.attr(0,2),1)
    s.send(7,(Seq(0,0,104,1,0) ++ Seq.fill(90)(0x1b))*)
    for i <- 0 until 360 do assertEquals(s.attr(i%20,i/20),i%4)

  test("PAL_TRN and ATTR_TRN use the next full LCD frame, PAL_SET can restore a masked screen"):
    val s = new Screen
    val palettes = new Array[Int](4096)
    palettes(511*8+2) = 31
    palettes(511*8+7) = 0x7c
    s.send(11)
    s.lcd(palettes,35)
    s.send(10,255,1)
    assertEquals(s.p.palette(1),0)
    s.lcd(palettes)
    val files = new Array[Int](4096)
    files(44*90) = 0xb1
    files(44*90+89) = 3
    s.send(21)
    s.lcd(files)
    s.send(23,2)
    s.send(10,255,1,0,0,0,0,0,0,0xc0+44)
    assertEquals(s.p.palette(1),31)
    assertEquals(s.p.palette(3),0x7c00)
    assertEquals(s.attr(0,0),2)
    assertEquals(s.attr(19,17),3)
    assertEquals(s.p.r(44),4)
    s.send(22,0)
    assertEquals(s.attr(0,0),0)
    s.send(22,44)
    assertEquals(s.attr(0,0),2)

  test("Both CHR_TRN halves, border priority, transparency and horizontal and vertical flips"):
    val s = new Screen
    for half <- 0 to 1 do
      val tiles = new Array[Int](4096)
      tiles(32+half*16) = 128
      s.send(19,half)
      s.lcd(tiles)
    val map = new Array[Int](4096)
    map(0) = 1
    map(1) = 0x90
    map(2) = 129
    map(3) = 0xd0
    map(2048+2) = 31
    map(2048+8) = 224
    map(2048+9) = 3
    map(2*(32*5+6)) = 1
    map(2*(32*5+6)+1) = 0x10
    s.send(20)
    s.lcd(map)
    assertEquals(s.rgb(0,6),0xff0000)
    assertEquals(s.rgb(15,6),0x00ff00)
    assertEquals(s.rgb(48,39),0xff0000)
    assertNotEquals(s.rgb(49,39),0xff0000)
    assertNotEquals(s.rgb(49,40),s.rgb(49,39))

  test("MASK_EN distinguishes freeze, black, backdrop, unmask and LCD disable"):
    val s = new Screen
    s.send(0,255,127,31,0,224,3)
    s.send(23,1)
    java.util.Arrays.fill(s.p.vram,8,2888,0xff00)
    s.update()
    assertEquals(s.rgb(48,40),0xff0000)
    s.send(23,2)
    assertEquals(s.rgb(48,40),0)
    s.send(23,3)
    assertEquals(s.rgb(48,40),0xffffff)
    s.send(22,64)
    java.util.Arrays.fill(s.p.vram,8,2888,0xff00)
    s.update()
    assertEquals(s.rgb(48,40),0x00ff00)
    s.link.blank()
    java.util.Arrays.fill(s.p.vram,8,2888,0)
    s.update()
    assertEquals(s.rgb(48,40),0x00ff00)

  test("DATA_TRN reconstructs WRAM from LCD, DATA_SND supports bank-zero mirrors and ICON_EN can lock packets"):
    val wram = new Array[Byte](131072)
    val s = new Screen(wram=wram)
    // A boot header must not consume any part of the following command.
    s.link.host.packet(Array(0xfb).padTo(16,0),s.link)
    val block = Array.tabulate(4096)(i => (i*73+i/8) & 255)
    s.send(16,0,0x80,0x7f)
    s.lcd(block)
    assert(java.util.Arrays.equals(wram.slice(0x18000,0x19000),block.map(_.toByte)))
    s.send(15,0,0x18,0,3,1,2,3)
    s.send(14,4)
    s.send(15,0,0x18,0,1,42)
    assertEquals(wram.slice(0x1800,0x1803).toList,List[Byte](1,2,3))

  test("JUMP runs the transferred 65C816 program and dispatches VBlank through its 24-bit NMI vector"):
    val root = Files.createTempDirectory("sgb-jump")
    val bytes = new Array[Byte](32768)
    bytes(0x146) = 3
    bytes(0x14b) = 0x33
    bytes(0x100) = 0x18
    bytes(0x101) = 0xfe.toByte
    val file = Files.write(root.resolve("jump.gb"),bytes)
    try
      val m = new Machine(Cartridge.load(file,root))
      for i <- 1 to 36 do m.frame(false)
      val gb = m.expansion.asInstanceOf[SuperGameBoy].gb
      def send(id: Int,args: Int*): Unit =
        def pin(n: Int): Unit = gb.write(0xff00,n)
        pin(0)
        pin(48)
        for b <- ((id*8+1) +: args).padTo(16,0); bit <- 0 until 8 do
          pin(if ((b >> bit) & 1) == 0 then 32 else 16)
          pin(48)
        pin(32)
        pin(48)
      // Enable NMI in bank $7F. The handler stores a signature in
      // $7F:4321 then returns to the WAI loop in the same bank.
      send(15,0,0x40,0x7f,9,0xa9,0x80,0x8f,0,0x42,0,0xcb,0x80,0xfd)
      send(15,0,0x41,0x7f,7,0xa9,0x42,0x8f,0x21,0x43,0x7f,0x40)
      send(18,0,0x40,0x7f,0,0x41,0x7f)
      for f <- 1 to 4 do m.frame(false)
      assertEquals(m.wram(0x14321).toInt,0x42)
      assertEquals(m.cpu.pb,0x7f0000)
      assert(m.cpu.waiting)
    finally
      Files.delete(file)
      Files.delete(root)

  test("SOU_TRN commits multiple blocks, jumps to the uploaded SPC700 program and exposes SOUND ports"):
    val apu = new Spc()
    val sound = new SgbSound(apu)
    val s = new Screen(sound)
    val broken = Array(1,0,0,5,77,255,255,0,6).padTo(4096,0)
    s.send(9)
    s.lcd(broken)
    assertEquals(apu.ram(0x500),0)
    // MOV A,$f4 / MOV $f6,A / MOV A,!$0500 / MOV $f7,A / STOP
    val code = Array(0xe4,0xf4,0xc4,0xf6,0xe5,0,5,0xc4,0xf7,0xff)
    val payload = (Array(1,0,0,5,77,code.length,0,0,6) ++ code ++ Array(0,0,0,6)).padTo(4096,0)
    s.send(9)
    s.lcd(payload)
    s.send(8,0x39,0,0,0)
    sound.run(128)
    assertEquals(apu.output(2),0x39)
    assertEquals(apu.output(3),77)

  private def checkTie(dynamics: Int, releasePhase: Int): Unit =
    val apu = new Spc()
    val sound = new SgbSound(apu)
    val score = new Array[Int](36)
    // Song table, phrase list, then eight channel pointers (only voice 0).
    Array(2,0x2b,6,0x2b,0,0,22,0x2b).copyToArray(score)
    // Tempo 128, duration 4, note, call $2B20 twice, rest.
    Array(0xe7,128,4,dynamics,0xad,0xef,32,0x2b,2,0xc9,0xc8,0).copyToArray(score,22)
    sound.transfer((Array(score.length,0,0,0x2b) ++ score ++ Array(0,0,0,4)).padTo(4096,0))
    sound.command(Array(0x41,0,0,0,1))
    for phase <- 0 to 24 do
      apu.dsp.samples = 0
      sound.run(2048)
      assertEquals(apu.dsp.reg(0x5c) & 1,if phase >= releasePhase then 1 else 0,s"phase $phase")

  test("N-SPC keeps a full-length note sounding across a repeated pattern of ties until the rest"):
    checkTie(0x7f,24)

  test("N-SPC applies a short gate only to the final segment of a tied pattern"):
    checkTie(0x17,18)

  test("SGB commands require both header flags, and an external BIOS stays in charge"):
    val dir = Files.createTempDirectory("sgb-firmware")
    val firmware = dir.resolve("SGB.sfc")
    try
      val data = new Array[Byte](32768)
      data(0x146) = 3
      assert(!SuperGameBoy.load(data,dir)._2.enhanced)
      data(0x14b) = 0x33
      val internal = SuperGameBoy.load(data,dir)._2
      assert(internal.enhanced && internal.builtinHost)
      Files.write(firmware,SgbBios.image().padTo(0x40000,0.toByte))
      val external = SuperGameBoy.load(data,dir)._2
      assert(external.enhanced && !external.builtinHost)
      val host = new SuperGameBoy(external,false,new Spc())
      host.writeHost(0x6003,129)
      val p = new Ppu(false)
      p.r(44) = 31
      host.present(p)
      assertEquals(p.r(44),31)
    finally
      Files.deleteIfExists(firmware)
      Files.delete(dir)

  test("SM83 sends MLT_REQ, then polls all four SNES pads over JOYP and stores the results"):
    val bytes = new Array[Byte](32768)
    bytes(0x146) = 3
    bytes(0x14b) = 0x33
    bytes(0x147) = 3
    bytes(0x149) = 2
    var pc = 0x100
    def emit(data: Int*): Unit = data.foreach { n => bytes(pc) = n.toByte; pc += 1 }
    def select(v: Int): Unit = emit(0x3e,v,0xe0,0)
    def sample(i: Int): Unit = emit(0xf0,0,0xea,i,0xa0)
    emit(0xc3,0x50,1)
    pc = 0x150
    emit(0x3e,10,0xea,0,0)
    select(0)
    select(48)
    for b <- Seq(0x89,3).padTo(16,0); bit <- 0 until 8 do
      select(if ((b >> bit) & 1) == 0 then 32 else 16)
      select(48)
    select(32)
    select(48)
    val loop = pc
    for i <- 0 until 4 do
      sample(3*i)
      select(32)
      sample(3*i+1)
      select(16)
      sample(3*i+2)
      select(48)
    emit(0xc3,loop,loop >> 8)
    val root = Files.createTempDirectory("sgb-input")
    val file = Files.write(root.resolve("tap.sgb"),bytes)
    try
      val cart = Cartridge.load(file,root)
      val m = new Machine(cart)
      m.ports(1).kind = DeviceKind.Multitap
      for i <- 0 until 4 do
        m.pads(i) = Buttons.mask(Seq(7,6,4,5)(i)) | Buttons.mask(Seq(8,0,2,3)(i))
      for f <- 1 to 72 do
        m.frame(false)
        if f >= 32 then
          for i <- 0 until 4 do
            val info = s"frame $f player ${i+1}"
            assertEquals(cart.ram(3*i) & 15,15-i,info)
            assertEquals(cart.ram(3*i+1) & 15,15-(1 << i),info)
            assertEquals(cart.ram(3*i+2) & 15,15-(1 << i),info)
      m.ports(1).kind = DeviceKind.Pad
      for f <- 1 to 3 do m.frame(false)
      for i <- 2 to 3; j <- 1 to 2 do assertEquals(cart.ram(3*i+j) & 15,15)
    finally
      Files.delete(file)
      Files.delete(root)
