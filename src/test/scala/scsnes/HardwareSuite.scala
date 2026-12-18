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

  test("Hires subscreen blends against the preceding main pixel and its layer enable") {
    for mode <- Seq(0,5,6) do
      val p = new Ppu(false)
      p.write(0,15)
      p.write(5,mode)
      if mode == 0 then p.write(51,8)
      p.write(11,1)
      p.write(44,1)
      p.write(45,1)
      p.write(48,2)
      p.write(49,1)
      p.palette(1) = 31
      p.palette(2) = 31 << 10
      // First main red, next sub blue, next main transparent (except in pseudo-hires).
      p.vram(0x1001) = if mode == 0 then 0x6080 else 0xa840
      p.draw(0)
      assertEquals(p.pixels(2) & 0xffffff,0xff00ff)
      if mode != 0 then assertEquals(p.pixels(4) & 0xffffff,0x0000ff)
  }

  test("Pseudo-hires carries math enable across a register write but not across lines") {
    val p = new Ppu(false)
    p.write(0,15)
    p.write(51,8)
    p.write(49,32)
    p.write(50,0x3f)
    p.palette(0) = 31 << 10
    p.writeAt(49,0,53,1,true,0)
    p.finish(1,true)
    assertEquals(p.pixels.slice(63,67).map(_ & 0xffffff).toList,List(0xff00ff,0xff00ff,255,255))
    p.write(49,32)
    p.finish(2,true)
    p.finish(3,true)
    assertEquals(p.pixels(1024) & 0xffffff,255)
  }

  test("Pseudo-hires fixed color, half intensity, subtraction and clipping affect both phases") {
    for (control,op,red) <- Seq((0,32,24),(0,96,12),(0,160,8),(192,32,8),(192,0,0)) do
      val p = new Ppu(false)
      p.write(0,15)
      p.write(51,8)
      p.write(48,control)
      p.write(49,op)
      p.write(50,0x28)
      p.palette(0) = 16
      p.draw(0)
      for x <- 1 to 4 do assertEquals((p.pixels(x) >> 16) & 255,math.round(red*255.0/31).toInt)
  }

  test("Mosaic starts on the next scanline and shares its vertical phase across BG enables") {
    val p = new Ppu(false)
    p.write(0,15)
    p.write(11,1)
    p.write(44,1)
    p.palette(1) = 31
    p.vram(0x1003) = 255
    p.write(6,0x32,2)
    p.write(6,0x31,3)
    for line <- 3 to 6 do p.draw(line)
    assertEquals((3 to 6).map(y => p.pixels(y*512) & 0xffffff),Seq(0xff0000,0xff0000,0xff0000,0))
  }

  test("Mosaic holds the first tile pixel across a mid-block character base change") {
    for mode <- 0 to 6; pseudo <- Seq(false,true); transparent <- Seq(false,true) do
      val p = new Ppu(false)
      p.write(0,15)
      p.write(5,mode)
      p.write(6,0x71)
      p.write(11,1)
      p.write(44,1)
      p.write(45,1)
      if pseudo then p.write(51,8)
      p.palette(1) = 31
      p.palette(2) = 31 << 5
      for i <- (if mode >= 5 then Seq(1,17) else Seq(1)) do
        p.vram(0x1000+i) = if transparent then 0 else 255
        p.vram(0x2000+i) = 0xff00
      // Only the first three dots have been emitted when BG12NBA changes.
      p.writeAt(11,2,24,1,true,1)
      p.finish(1,true)
      val scale = if pseudo || mode >= 5 then 2 else 1
      val first = if transparent then 0 else 0xff0000
      assertEquals(p.pixels.take(9*scale).map(_ & 0xffffff).toList,
        List.fill(8*scale)(first) ++ List.fill(scale)(0xff00),s"mode=$mode pseudo=$pseudo")
  }

  test("Mosaic keeps the CGRAM bus index but accepts palette changes on skipped and drawn lines") {
    for render <- Seq(false,true) do
      val p = new Ppu(false)
      p.write(0,15)
      p.write(6,0x71)
      p.write(11,1)
      p.write(44,1)
      p.palette(1) = 31
      p.palette(2) = 31 << 5
      p.vram(0x1001) = 255
      p.vram(0x2001) = 0xff00
      p.writeAt(11,2,24,1,render,1)
      assertEquals(p.readAt(59,25,1,0,true,render),31)
      p.write(33,0)
      p.writeAt(34,0,26,1,render,0)
      p.writeAt(34,124,27,1,render,0)
      assertEquals(p.palette(1),0x7c00)
      assertEquals(p.palette(2),0x03e0)
      p.finish(1,render)
      if render then
        assertEquals(p.pixels.take(9).map(_ & 0xffffff).toList,
          List.fill(6)(0xff0000) ++ List(255,255,0xff00))
  }

  test("Horizontal mosaic finishes the current group before reloading a new width") {
    for mode <- 0 to 6; size <- Seq(1,3,6) do
      val p = new Ppu(false)
      p.write(0,15)
      p.write(5,mode)
      p.write(6,0x41)
      p.write(11,1)
      p.write(44,1)
      p.write(45,1)
      p.palette(1) = 31
      p.palette(2) = 31 << 5
      for row <- 0 until 8 do
        p.vram(0x1000+row) = 255
        p.vram(0x2000+row) = 0xff00
        if mode >= 5 then p.vram(0x2010+row) = 0xff00
      p.writeAt(11,2,23,1,true,1)
      p.writeAt(6,((size-1)<<4)|1,24,1,true,0x41)
      p.writeAt(11,3,27,1,true,2)
      p.finish(1,true)
      val scale = if mode >= 5 then 2 else 1
      val expected = List.fill(5*scale)(0xff0000) ++ List.fill(size*scale)(0xff00) ++ List.fill(scale)(0)
      assertEquals(p.pixels.take(expected.size).map(_ & 0xffffff).toList,expected,s"mode=$mode size=$size")
  }

  test("Changing mosaic width from one starts a group on the next dot") {
    val p = new Ppu(false)
    p.write(0,15)
    p.write(6,1)
    p.write(11,1)
    p.write(44,1)
    p.palette(1) = 31
    for row <- 0 until 8 do p.vram(0x1000+row) = 0x10
    p.writeAt(6,0x31,24,1,true,1)
    p.finish(1,true)
    assertEquals(p.pixels.take(8).map(_ & 0xffffff).toList,
      List.fill(3)(0) ++ List.fill(4)(0xff0000) ++ List(0))
  }

  test("Enabling mosaic after a tile base change selects the pixel latched while disabled") {
    val p = new Ppu(false)
    p.write(0,15)
    p.write(6,0x72)
    p.write(11,1)
    p.write(44,1)
    p.palette(1) = 31
    p.palette(2) = 31 << 5
    p.vram(0x1001) = 255
    p.vram(0x2001) = 0xff00
    p.writeAt(11,2,23,1,true,1)
    p.writeAt(6,0x71,25,1,true,0x72)
    p.finish(1,true)
    assertEquals(p.pixels.take(8).map(_ & 0xffffff).toList,
      List.fill(2)(0xff0000) ++ List.fill(2)(0xff00) ++ List.fill(4)(0xff0000))
  }

  test("Mode 7 mosaic holds the coordinate before applying horizontal flip for BG1 and EXTBG") {
    for bg <- Seq(1,2) do
      val p = new Ppu(false)
      p.write(0,15)
      p.write(5,7)
      p.write(6,0x70 | bg)
      p.write(51,64)
      p.write(44,bg)
      p.write(27,0)
      p.write(27,1)
      p.palette(1) = 31
      p.palette(2) = 31 << 5
      p.vram(0) = 0x100
      p.vram(7) = 0x200
      p.writeAt(26,1,24,1,true,0)
      p.finish(1,true)
      assertEquals(p.pixels.take(9).map(_ & 0xffffff).toList,List.fill(3)(0xff0000) ++ List.fill(6)(0xff00))
  }

  test("Mode 7 reloads the new coordinate step at the old block boundary") {
    for bg <- Seq(1,2); hires <- Seq(false,true) do
      val p = new Ppu(false)
      p.write(0,15)
      p.write(5,7)
      p.write(6,0x40 | bg)
      p.write(51,if hires then 72 else 64)
      p.write(44,bg)
      p.write(45,bg)
      p.write(27,0)
      p.write(27,1)
      p.palette(1) = 31
      p.palette(2) = 31 << 5
      p.vram(0) = 0x100
      p.vram(3) = 0x200
      p.writeAt(6,0x20 | bg,23,1,true,0)
      p.finish(1,true)
      val scale = if hires then 2 else 1
      val expected = List.fill(5*scale)(0xff0000) ++ List.fill(3*scale)(0xff00) ++ List.fill(scale)(0)
      assertEquals(p.pixels.take(expected.size).map(_ & 0xffffff).toList,expected)
  }

  test("High resolution mosaic counts pairs of screen pixels") {
    for mode <- Seq(5,6) do
      val p = new Ppu(false)
      p.write(0,15)
      p.write(5,mode)
      p.write(6,0x11)
      p.write(11,1)
      p.write(44,1)
      p.write(45,1)
      p.palette(1) = 31
      p.vram(0x1001) = 128
      p.draw(0)
      assertEquals(p.pixels.take(5).map(_ & 0xffffff).toList,List.fill(4)(0xff0000) :+ 0)
  }

  test("Mode 7 EXTBG uses BG2 horizontal and BG1 vertical mosaic enables") {
    for mask <- Seq(1,2,3) do
      val p = new Ppu(false)
      p.write(0,15)
      p.write(5,7)
      p.write(6,0x10 | mask)
      p.write(51,64)
      p.write(44,2)
      for reg <- Seq(27,30) do
        p.write(reg,0)
        p.write(reg,1)
      p.palette(1) = 31
      p.vram(8) = 0x100
      p.draw(0)
      p.draw(1)
      assertEquals(p.pixels(1) & 0xffffff,if (mask & 2) != 0 then 0xff0000 else 0)
      assertEquals(p.pixels(512) & 0xffffff,if (mask & 1) != 0 then 0xff0000 else 0)
  }

  test("Mode 6 BG3 uses one offset per 16 hires pixels even with tall cells") {
    for tall <- Seq(false,true); fine <- 0 until 8; scroll <- Seq(0,8,248,504) do
      val p = new Ppu(false)
      p.write(0,15)
      p.write(5,if tall then 0x46 else 6)
      p.write(9,9) // two horizontal BG3 pages at $0800 and $0c00
      p.write(11,1)
      p.write(44,1)
      p.write(45,1)
      p.write(13,fine)
      p.write(13,0)
      p.write(17,scroll & 255)
      p.write(17,scroll >> 8)
      // Both halves of every BG1 cell encode the source row in its color.
      for row <- 0 until 8 do
        val c = row+1
        for tile <- 0 to 1 do
          p.vram(0x1000+16*tile+row) = (c & 1)*255 | ((c >> 1) & 1)*0xff00
          p.vram(0x1008+16*tile+row) = ((c >> 2) & 1)*255 | ((c >> 3) & 1)*0xff00
        p.palette(c) = c
      // Even BG3 rows supply both offsets for tall cells. Low bits only
      // change vertical scroll, so the row number identifies the lookup.
      for i <- 0 until 64 do
        val page = if i < 32 then 0x800 else 0xc00
        val row = if tall then 0 else 32
        p.vram(page+row+(i & 31)) = 0x2000 | (1+(i*5+i/32)%7)
      p.draw(0)
      for x <- 0 until 512 do
        val col = (x+2*fine)/16
        val entry = (scroll/8+col-1) & 63
        val dy = if col == 0 then 0 else 1+(entry*5+entry/32)%7
        val red = (((1+dy)&7)+1)*255
        assertEquals((p.pixels(x) >> 16)&255,(red+15)/31,s"tall=$tall fine=$fine scroll=$scroll x=$x")
  }

  test("Mode 6 tall BG3 cells fetch horizontal and vertical offsets across four map pages") {
    val p = new Ppu(false)
    p.write(0,15)
    p.write(5,0x46)
    p.write(9,0x13) // four pages at $1000, $1400, $1800, $1c00
    p.write(11,3)
    p.write(44,1)
    p.write(45,1)
    p.write(17,248)
    p.write(17,0)
    p.write(18,248)
    p.write(18,1) // BG3 VOFS=504: row 31, then row 32 at VOFS+8
    p.vram(0x1000+31*32+31) = 0x2008
    p.vram(0x1400+31*32) = 0x2010
    p.vram(0x1800+31) = 0x2008
    p.vram(0x1c00) = 0x2010
    // BG1 has one red cell at (2,1) and one green cell at (4,2).
    p.vram(32+2) = 2
    p.vram(64+4) = 4
    for tile <- 2 to 5 do p.vram(0x3001+tile*16) = if tile < 4 then 255 else 0xff00
    p.palette(1) = 31
    p.palette(2) = 31 << 5
    p.draw(0)
    assertEquals(p.pixels.take(48).map(_ & 0xffffff).toList,
      List.fill(16)(0) ++ List.fill(16)(0xff0000) ++ List.fill(16)(0xff00))
  }

  test("16x16 BG3 offset cells repeat horizontally and sample VOFS and VOFS+8 separately") {
    val p = new Ppu(false)
    p.write(0,15)
    p.write(5,0x42)
    p.write(9,8)
    p.write(11,1)
    p.write(44,1)
    // BG1 tile color identifies both axes in the first six columns.
    for row <- 0 to 2; col <- 0 to 5 do
      val id = 1+row*6+col
      p.vram(row*32+col) = id
      p.vram(0x1000+id*16+1) = 255
      p.vram(row*32+col) |= ((row*2+col)&7) << 10
    for i <- 0 to 7 do p.palette(1+16*i) = 1+i
    p.vram(0x800) = 0x2008
    p.vram(0x820) = 0x2010
    p.draw(0)
    def red(x: Int) = (p.pixels(x) >> 16) & 255
    // The first cell overrides both axes for columns 1 and 2.
    assertEquals(Seq(0,8,16,24).map(red),Seq(8,41,49,33))
    p.write(18,8)
    p.write(18,0)
    p.draw(0)
    assertEquals(Seq(0,8,16,24).map(red),Seq(8,58,66,33))
  }

  test("mixed scanlines keep their colors across HDMA, vblank and frame boundaries") {
    val p = new Ppu(false)
    p.beginFrame()
    p.write(0,15)
    p.palette(0) = 31
    p.draw(0)
    p.write(51,8)
    p.palette(0) = 31 << 5
    p.draw(1)
    p.write(51,0)
    p.palette(0) = 31 << 10
    p.draw(2)
    p.endLine(p.height+1)
    assertEquals(p.width,512)
    for x <- 0 until 512 do
      assertEquals(p.pixels(x),0xffff0000)
      assertEquals(p.pixels(512+x),0xff00ff00)
      assertEquals(p.pixels(1024+x),0xff0000ff)
    p.beginFrame()
    p.draw(0)
    p.endLine(p.height+1)
    p.write(5,5)
    assertEquals(p.width,256)
  }

  test("Small LoROM SRAM upper mirrors survive CPU writes, DMA reads and a save reload") {
    for exponent <- Seq(1,3,5) do
      val b = rom()
      b(0x7fd8) = exponent.toByte
      // Write through $70:ffff, then DMA the same byte from $ff:ffff to WRAM.
      val code = Seq(0xa9,0x6b,0x8f,0xff,0xff,0x70,0xa9,1,0x8d,0x0b,0x42,0xdb)
      code.zipWithIndex.foreach((v,i) => b(i) = v.toByte)
      val m = new Machine(Cartridge.parse(b))
      Seq(0,0x80,255,255,255,1,0).zipWithIndex.foreach((v,i) => m.write(0x4300+i,v))
      m.frame(false)
      assert(m.cpu.stopped)
      assertEquals(m.wram(0).toInt,0x6b)
      assertEquals(m.read(0x707fff),0x6b)
      m.write(0x7d8000,0x5c)
      m.write(0x7e8000,0x13)
      m.write(0x7f8000,0x14)
      assertEquals(m.read(0x700000),0x5c)
      val dir = Files.createTempDirectory("scsnes-lorom-mirror")
      val file = dir.resolve(m.cart.id+".srm")
      try
        m.cart.save(dir)
        assertEquals(Files.size(file),1024L << exponent)
        val restored = Cartridge.parse(b)
        restored.restore(dir)
        val other = new Machine(restored)
        for bank <- (0x70 to 0x7d) ++ (0xf0 to 0xff) do
          assertEquals(other.read((bank << 16) | 0x8000),0x5c)
          assertEquals(other.read((bank << 16) | 0xffff),0x6b)
      finally
        Files.deleteIfExists(file)
        Files.deleteIfExists(dir)
  }

  test("A 2 MiB LoROM with volatile RAM mirrors A15 without creating a save") {
    val b = rom().padTo(0x200000,0.toByte)
    b(0x7fd6) = 1
    b(0x7fd7) = 11
    b(0x7fd8) = 5
    val m = new Machine(Cartridge.parse(b))
    m.write(0xff8001,0x33)
    assertEquals(m.read(0x700001),0x33)
    assert(!m.cart.battery)
    val dir = Files.createTempDirectory("scsnes-volatile")
    try
      m.cart.save(dir)
      assert(!Files.exists(dir.resolve(m.cart.id+".srm")))
    finally Files.deleteIfExists(dir)
  }

  test("Large LoROM, large SRAM and ROM-only boards keep upper banks mapped to ROM") {
    for (length,romSize,ramSize) <- Seq((0x400000,12,3),(0x400000,11,3),(0x10000,12,3),(0x10000,6,6),(0x10000,6,0)) do
      val b = rom().padTo(length,0.toByte)
      b(0x7fd7) = romSize.toByte
      b(0x7fd8) = ramSize.toByte
      if ramSize == 0 then b(0x7fd6) = 0
      b(0x380123 & (length-1)) = 0x42
      val m = new Machine(Cartridge.parse(b))
      m.write(0x700123,0x55)
      m.write(0x708123,0x77)
      assertEquals(m.read(0xf08123),0x42)
      if ramSize != 0 then assertEquals(m.read(0xf00123),0x55)
  }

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
  test("PPU1 and PPU2 independently retain open bus bits across CPU accesses") {
    val m = new Machine(Cartridge.parse(rom()))
    m.ppu.oam(0) = 0x51
    m.ppu.palette(0) = 0x1abc
    assertEquals(m.read(0x2138),0x51)
    assertEquals(m.read(0x213b),0xbc)
    m.write(0x123,0)
    assertEquals(m.read(0x2104),0x51)
    assertEquals(m.read(0x213b),0x9a)
    assertEquals(m.read(0x213e)&16,16)
    m.ppu.latch(0x1a0,0x4f)
    assertEquals(m.read(0x213c),0xa0)
    assertEquals(m.read(0x213c),0xa1)
    assertEquals(m.read(0x213f)&32,32)
  }

  test("DMA visible progress across fields, prefetched instruction and completion") {
    val bytes = rom()
    // STA $420B starts a bank transfer. INC $01 must run just once afterwards.
    Array(0xa9,1,0x8d,0x0b,0x42,0xe6,1,0xdb).map(_.toByte).copyToArray(bytes)
    val m = new Machine(Cartridge.parse(bytes))
    // Mode 0, increment from $7E0000, zero count selects 65536 bytes.
    Seq(0,0xc0,0,0,0x7e,0,0).zipWithIndex.foreach((v,i) => m.write(0x4300+i,v))
    def word(at: Int): Int = m.read(at) | (m.read(at+1)<<8)
    m.frame(false)
    val sent = word(0x4302)
    assert(sent > 42000 && sent < 45000)
    assertEquals(word(0x4305),65536-sent)
    assertEquals(m.read(1),0)
    m.frame(false)
    assertEquals(word(0x4302),0)
    assertEquals(word(0x4305),0)
    assertEquals(m.read(1),1)
    assert(m.cpu.stopped)
  }

  test("VRAM ports step while blocked and prefetch only during forced or vertical blank") {
    for height <- Seq(224,239) do
      val p = new Ppu(false)
      p.write(51,if height == 239 then 4 else 0)
      p.write(21,128)
      p.vram(0) = 0x1234
      p.vram(1) = 0x5678
      p.write(22,0,1) // prefetch in forced blank
      p.write(0,15,1)
      assertEquals(p.read(57,100,1,0),0x34)
      assertEquals(p.read(58,300,1,0),0x12)
      assertEquals(p.read(57,300,1,0),0) // preceding refill denied, even in HBlank
      p.write(22,0,height)
      p.write(24,0xab,height)
      p.write(25,0xcd,height)
      assertEquals(p.vram(0),0x1234)
      p.write(24,0xef,height+1)
      p.write(25,0x45,height+1)
      assertEquals(p.vram(1),0x45ef)
      assertEquals(p.read(57,0,height+1,0),0)
      p.write(22,1,height+1)
      assertEquals(p.read(57,0,height+1,0),0xef)
  }

  test("CPU and DMA respect VRAM ownership even when a transfer starts during display") {
    val m = new Machine(Cartridge.parse(rom()))
    m.write(0x2100,15)
    m.write(0x2118,0x80)
    m.wram(512) = 42
    Seq(0,24,0,2,126,1,0).zipWithIndex.foreach((v,i) => m.write(0x4300+i,v))
    m.write(0x420b,1)
    m.write(0x2100,128)
    m.write(0x2118,0x5a)
    assertEquals(m.ppu.vram.take(3).toList,List(0,0,0x5a))
  }

  test("A bank DMA spanning two fields writes only the part inside vertical blank") {
    val bytes = rom()
    Array(0xa9,1,0x8d,0x0b,0x42,0xdb).map(_.toByte).copyToArray(bytes)
    val m = new Machine(Cartridge.parse(bytes))
    java.util.Arrays.fill(m.wram,0x5a.toByte)
    m.write(0x2100,15)
    m.write(0x2115,128)
    m.write(0x4300,1)
    m.write(0x4301,24)
    m.write(0x4304,0x7e)
    m.frame(false)
    m.frame(false)
    assert(m.cpu.stopped)
    // Each line has 1364 clocks minus 40 for refresh. Allow a partial
    // word at either edge and the initial reset and DMA setup cycles.
    val words = m.ppu.vram
    val start = words.indexWhere(_ != 0)
    val end = words.lastIndexWhere(_ != 0)
    assert(start > 18500 && start < 18620)
    assert(end > 21600 && end < 21700)
    assert(words.slice(start+1,end).forall(_ == 0x5a5a))
  }

  test("OAM and CGRAM hold separate low bytes across interleaved writes") {
    val p = new Ppu(false)
    p.write(4,0x13)
    p.write(34,0x57)
    p.write(4,0x24)
    p.write(34,0xe8)
    assertEquals(p.oam.take(2).toList,List(0x13,0x24))
    assertEquals(p.palette(0),0x6857)
  }

  test("STAT78 cannot clear the counter latch while WRIO holds the input low") {
    val m = new Machine(Cartridge.parse(rom()))
    m.write(0x4201,0)
    for _ <- 1 to 2 do assertEquals(m.read(0x213f)&64,64)
    m.write(0x4201,128)
    assertEquals(m.read(0x213f)&64,64)
    assertEquals(m.read(0x213f)&64,0)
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
  test("latched horizontal counter counts both long dots except on the short line") {
    for length <- List(1360,1364,1368) do
      val dots = (0 until length).map(Ppu.dot(_,length == 1360))
      assertEquals(dots.last,if length == 1368 then 340 else 339)
      assertEquals(dots.distinct,(0 to dots.last).toIndexedSeq)
      for (dot,clocks) <- dots.groupBy(identity) do
        assertEquals(clocks.size,if length > 1360 && (dot == 323 || dot == 327) then 6 else 4)
  }

  test("Windows Snes9x defaults map each pad bit without keypad or pause collisions") {
    import javafx.scene.input.KeyCode.*
    for (code,i) <- Seq(C,X,ENTER,SPACE,UP,DOWN,LEFT,RIGHT,V,D,A,S).zipWithIndex do
      assertEquals(Buttons.key(code),0x8000 >> i)
      assertEquals(NttKeys.key(code),0)
    assertEquals(Buttons.key(P),0)
    assertEquals(Buttons.key(BACK_SPACE),0)
  }

  test("NTT Data Keypad sends the signature, all 15 extra keys and high trailing bits on either port") {
    import javafx.scene.input.KeyCode.*
    val bindings = Seq(DIGIT0,DIGIT1,DIGIT2,DIGIT3,DIGIT4,DIGIT5,DIGIT6,DIGIT7,DIGIT8,DIGIT9,K,H,PERIOD,BACK_SPACE,END)
    val keypad = Seq(NUMPAD0,NUMPAD1,NUMPAD2,NUMPAD3,NUMPAD4,NUMPAD5,NUMPAD6,NUMPAD7,NUMPAD8,NUMPAD9,
      MULTIPLY,ADD,DECIMAL,SUBTRACT,DIVIDE)
    for port <- 0 to 1 do
      val m = new Machine(Cartridge.parse(rom()))
      val p = m.ports(port)
      p.kind = DeviceKind.NttKeypad
      m.pads(port) = 0xb45f
      def read() = m.read(0x4016+port)&3
      for i <- bindings.indices do
        p.keypad = NttKeys.key(bindings(i))
        assertEquals(p.keypad,NttKeys.key(keypad(i)))
        m.write(0x4016,1)
        assertEquals(read(),1)
        m.write(0x4016,0)
        p.release()
        val packet = (1 to 32).foldLeft(0)((v,_) => (v<<1) | read())
        assertEquals(packet,0xb4540000 | (if i == 14 then 1 else 0x8000 >> i))
        assertEquals(read(),1)
      assertEquals(p.keypad,0)
  }

  test("Automatic JOY1/JOY2 polling leaves the NTT extension available to serial reads") {
    for port <- 0 to 1 do
      val m = new Machine(Cartridge.parse(rom()))
      m.ports(port).kind = DeviceKind.NttKeypad
      m.ports(port).keypad = 0xffff
      m.pads(port) = 0x8050
      m.write(0x4200,1)
      m.frame(false)
      val address = 0x4218+port*2
      assertEquals(m.read(address) | (m.read(address+1)<<8),0x8054)
      assertEquals((1 to 16).foldLeft(0)((v,_) => (v<<1) | (m.read(0x4016+port)&1)),0xfffd)
      m.ports(port).kind = DeviceKind.Pad
      assertEquals(m.ports(port).keypad,0)
  }

  test("auto-read strobe, sampling, partial results and 4224-clock busy interval") {
    val pads = Array(0xab50,0xc300,0x2280,0,0,0x7ff0,0,0)
    val ports = Array.tabulate(2)(new ControllerPort(pads,_))
    ports.foreach(_.kind = DeviceKind.Multitap)
    val io = Array.fill(0x400)(0xff)
    val joy = new JoypadReader(ports,io)
    def result = (0x218 until 0x220 by 2).map(i => io(i)+256*io(i+1)).toList
    val start = 225*1364 + 298
    joy.start(225*1364,2)
    joy.advance(start-1)
    assert(!joy.busy)
    assertEquals(result,List.fill(4)(65535))
    joy.advance(start)
    assert(joy.busy && joy.strobe)
    assertEquals(result,List.fill(4)(0))
    joy.advance(start+128)
    assert(!joy.strobe)
    pads(0) = 0
    joy.advance(start+383)
    assertEquals(result,List.fill(4)(0))
    val expected = List(0xab50,0xc300,0x7ff0,0x2280)
    for bit <- 1 to 16 do
      val time = start+128+bit*256
      joy.advance(time-1)
      assert(joy.busy)
      assertEquals(result,expected.map(_ >> (17-bit)))
      joy.advance(time)
      assertEquals(result,expected.map(_ >> (16-bit)))
    assert(!joy.busy)
    io(0x200) = 0
    joy.start(225*1364,2)
    joy.advance(start+5000)
    assert(!joy.busy && !joy.strobe)
    assertEquals(result,expected)
  }

  test("SETINI changes respect the strobe boundary and never rewind an in-flight read") {
    for phase <- 0 until 256 by 2; delta <- Seq(-2,0,2,130,2000) do
      val pads = Array(0x8420,0,0,0,0,0,0,0)
      val io = new Array[Int](1024)
      io(0x200) = 1
      val joy = new JoypadReader(Array.tabulate(2)(new ControllerPort(pads,_)),io)
      def result = io(0x218) | (io(0x219)<<8)
      def edge(line: Int) = ((line*1364+phase+130+255) & ~255)-phase
      val first = edge(225)
      val second = edge(240)
      joy.setVblank(0,225,phase)
      joy.setVblank(first+delta,240,phase)
      assertEquals(joy.busy,delta >= 0)
      assertEquals(joy.strobe,delta >= 0 && delta < 128)
      joy.advance(first+4224)
      assert(!joy.busy)
      assertEquals(result,if delta < 0 then 0 else 0x8420)
      pads(0) = 0x1080
      joy.advance(second)
      assert(joy.busy && joy.strobe)
      joy.advance(second+4224)
      assertEquals(result,0x1080)
      assert(!joy.busy)
  }

  test("Selecting the earlier blank line cannot start a read in the past") {
    val pads = Array.fill(8)(0x8000)
    val io = new Array[Int](1024)
    io(0x200) = 1
    val joy = new JoypadReader(Array.tabulate(2)(new ControllerPort(pads,_)),io)
    joy.setVblank(0,240,2)
    joy.setVblank(225*1364+300,225,2)
    joy.advance(250*1364)
    assert(!joy.busy && !joy.strobe)
    assertEquals(io(0x219),0)
  }

  test("Automatic and manual strobes capture only on the shared falling edge") {
    for manual <- Seq(false,true); resume <- Seq(100,128,255,256) do
      val pads = Array.fill(8)(0)
      val ports = Array.tabulate(2)(new ControllerPort(pads,_))
      val io = new Array[Int](1024)
      val joy = new JoypadReader(ports,io)
      def enable(value: Int): Unit =
        io(0x200) = value
        joy.controlChanged()
      val start = 225*1364+298
      enable(1)
      joy.start(225*1364,2)
      joy.advance(start+30)
      joy.write(manual)
      pads(0) = 0x8120
      enable(0)
      assert(!joy.busy)
      assertEquals(joy.strobe,manual)
      pads(0) = 0x4320
      joy.advance(start+resume)
      enable(1)
      assertEquals(joy.strobe,manual || resume < 128)
      assertEquals(joy.busy,resume < 256)
      joy.advance(start+resume.max(128))
      pads(0) = 0x2230
      joy.write(false)
      joy.advance(start+4224)
      val expected = if resume == 256 then 0 else if manual then 0x2230 else if resume < 128 then 0x4320 else 0x8120
      assertEquals(io(0x218) | (io(0x219)<<8),expected,s"manual=$manual resume=$resume")
  }

  test("Cancelling between sample and shift preserves all four partial words and the serial position") {
    for bits <- 0 until 16 do
      val pads = Array(0xab50,0xc300,0x2280,0,0,0x7ff0,0,0)
      val ports = Array.tabulate(2)(new ControllerPort(pads,_))
      ports.foreach(_.kind = DeviceKind.Multitap)
      val io = Array.fill(1024)(255)
      val joy = new JoypadReader(ports,io)
      val start = 225*1364+298
      joy.start(225*1364,2)
      joy.advance(start+256*(bits+1))
      for v <- Seq(0,1) do
        io(0x200) = v
        joy.controlChanged()
        assert(!joy.busy)
      joy.advance(start+4224)
      for (slot,i) <- Seq(0,1,5,2).zipWithIndex do
        assertEquals(io(0x218+2*i) | (io(0x219+2*i)<<8),pads(slot) >> (16-bits))
      def next(slot: Int) = if bits == 15 then 1 else (pads(slot) >> (14-bits)) & 1
      assertEquals(ports(0).read(joy.strobe,255),next(0) | (next(5)<<1))
      assertEquals(ports(1).read(joy.strobe,255),next(1) | (next(2)<<1))
  }

  test("CPU samples busy, serial pads and JOY1 before the last four clocks of a read") {
    for pal <- Seq(false,true); v <- Seq(225,240); (reg,offset) <- Seq(
      (0x4212,0),(0x4016,256),(0x4017,256),(0x4016,512),(0x4017,512),(0x4218,384),(0x4212,4224)
    ); delta <- (if offset == 256 then Seq(-64,64) else Seq(-4,-2,0,2)) do
      val b = rom(pal=pal)
      val trigger = if v == 225 then 307198 else 327678
      val at = trigger+offset+delta
      val refreshes = at/1364 + (if at%1364 >= 540 then 1 else 0)
      val delay = at-186-refreshes*40-(if reg < 0x4200 then 32 else 26)
      val pairs = delay%14/2
      val nops = delay/14-pairs
      java.util.Arrays.fill(b,0,nops,0xea.toByte)
      val code = Array.fill(pairs)(Array(0xa9,0)).flatten ++ Array(0xad,reg&255,reg>>8,0x85,0,0xdb)
      code.map(_.toByte).copyToArray(b,nops)
      val m = new Machine(Cartridge.parse(b))
      // Bracket refresh for B to Y, then probe the exact edge for Y to Select.
      m.pads(0) = if offset == 256 then 0x8000 else 0xc000
      m.pads(1) = m.pads(0)
      m.write(0x2133,if v == 240 then 4 else 0)
      m.write(0x4200,1)
      m.frame(false)
      val rising = offset == 0 || offset == 384
      assertEquals(m.wram(0)&1,if (delta >= 0) == rising then 1 else 0,s"$pal $v $reg $offset $delta")
  }

  test("65C816 disabling auto-read after the first bit cancels the transfer even on immediate re-enable") {
    for pal <- Seq(false,true); padding <- 0 until 8 do
      val image = rom(pal=pal)
      // Read JOY1L until the first B bit arrives. Clear NMITIMEN then
      // restore A=1 before another serial bit can be shifted in.
      val program = Seq(0xa9,1,0x8d,0,0x42) ++ Seq.fill(padding)(0xea) ++
        Seq(0xad,0x18,0x42,0xf0,0xfb,0x9c,0,0x42,0x8d,0,0x42,
          0xad,0x12,0x42,0x85,0x20,0xdb)
      program.map(_.toByte).copyToArray(image)
      val m = new Machine(Cartridge.parse(image))
      m.pads(0) = 0xb450
      m.frame(false)
      assert(m.cpu.stopped)
      assertEquals(m.wram(0x20) & 1,0)
      assertEquals(m.read(0x4218) | (m.read(0x4219)<<8),1)
      m.frame(false)
      assertEquals(m.read(0x4218) | (m.read(0x4219)<<8),0xb450)
  }

  test("NMI can postpone automatic input before the line 225 strobe without losing line 240") {
    for pal <- Seq(false,true) do
      val image = rom(pal=pal)
      // Line 225: the first NMI changes SETINI before H=298. At V=230
      // the IRQ handler snapshots JOY1. The second NMI leaves SETINI set.
      val main = Array(0xa9,230,0x8d,9,0x42,0x9c,10,0x42,
        0xa9,0xa1,0x8d,0,0x42,0x58,0xcb,0x80,0xfd)
      val nmi = Array(0xa9,4,0x8d,0x33,0x21,0x40)
      val irq = Array(0xad,0x11,0x42,0xad,0x18,0x42,0x85,0,0xad,0x19,0x42,0x85,1,
        0xa9,1,0x85,2,0x40)
      main.map(_.toByte).copyToArray(image)
      nmi.map(_.toByte).copyToArray(image,0x100)
      irq.map(_.toByte).copyToArray(image,0x200)
      Array(0,0x81,0,0x80,0,0x82).map(_.toByte).copyToArray(image,0x7ffa)
      val m = new Machine(Cartridge.parse(image))
      m.pads(0) = 0x8420
      m.frame(false)
      assertEquals(m.wram(2).toInt,1)
      assertEquals((m.wram(0)&255) | ((m.wram(1)&255)<<8),0)
      assertEquals(m.read(0x4218) | (m.read(0x4219)<<8),0x8420)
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

  test("DMA defers IRQ and NMI polling for the first resumed CPU cycle only") {
    for nmi <- Seq(false,true); short <- Seq(true,false) do
      val b = rom()
      // DMA starts after fetching INX (two cycles) or LDA dp (three).
      // Only INX has its last cycle immediately on return from DMA.
      val first = if short then Seq(0xe8) else Seq(0xa5,0x20)
      val code = Seq(0x58,0xa9,1,0x8d,0x0b,0x42) ++ first ++ Seq(0xe8,0xdb)
      code.zipWithIndex.foreach((v,i) => b(i) = v.toByte)
      val vector = if nmi then 0x7ffa else 0x7ffe
      b(vector) = 0x40
      b(vector+1) = 0x80.toByte
      b(0x40) = 0xc8.toByte // INY, STP
      b(0x41) = 0xdb.toByte
      val m = new Machine(Cartridge.parse(b))
      val count = if nmi then 40000 else 256
      Seq(8,0,0,0,0x7e,count & 255,count >> 8).zipWithIndex.foreach((v,i) => m.write(0x4300+i,v))
      m.write(0x4207,160)
      m.write(0x4208,0)
      m.write(0x4200,if nmi then 128 else 16)
      m.frame(false)
      val label = s"nmi=$nmi short=$short"
      assertEquals(m.cpu.y,1,label)
      assertEquals(m.cpu.x,if short then 2 else 0,label)
      assertEquals(m.read(0x1fe),8,label)
      assertEquals(m.read(0x1ff),128,label)
  }

  test("5A22 WAI polls every idle cycle and spends one extra idle waking on masked and vectored IRQ") {
    for pal <- Seq(false,true); masked <- Seq(true,false); h <- 55 to 90 do
      val image = rom(pal=pal)
      val entry = if masked then 0 else 1
      image(0) = 0x58 // CLI when unmasked
      image(entry) = 0xcb.toByte
      image(entry+1) = 0xdb.toByte
      image(0x7ffe) = 0
      image(0x7fff) = 0x81.toByte
      val target = if masked then entry+1 else 0x100
      Array(0xad,0x37,0x21,0xdb).map(_.toByte).copyToArray(image,target)
      val m = new Machine(Cartridge.parse(image))
      m.write(0x4207,h)
      m.write(0x4208,0)
      m.write(0x4200,16)
      m.frame(false)
      // First idle follows opcode fetch. IRQ becomes visible one
      // comparator poll after the match. SLHV samples 4 clocks before
      // LDA ends. All accesses are before the first DRAM refresh.
      val first = 186 + entry*14 + 8
      val wake = first + ((4*h+18-first+5)/6)*6
      val latch = wake + 12 + (if masked then 0 else 54) + 26
      assertEquals(m.cpu.pc,0x8000+target+4)
      assertEquals(m.read(0x213c),latch/4,s"pal=$pal masked=$masked H=$h")
  }

  test("WAI wakes on NMI across DRAM refresh and returns to the instruction after WAI") {
    for pal <- Seq(false,true); v <- Seq(225,240); prefix <- 0 to 2 do
      val image = rom(pal=pal)
      java.util.Arrays.fill(image,0,prefix,0xea.toByte)
      image(prefix) = 0xcb.toByte
      image(prefix+1) = 0xe8.toByte
      image(prefix+2) = 0xdb.toByte
      image(0x7ffa) = 0
      image(0x7ffb) = 0x81.toByte
      Array(0xad,0x37,0x21,0x40).map(_.toByte).copyToArray(image,0x100)
      val m = new Machine(Cartridge.parse(image))
      m.write(0x2133,if v == 240 then 4 else 0)
      m.write(0x4200,128)
      m.frame(false)
      // Remove the refresh stalls before rounding to the next idle.
      val phase = 186 + prefix*14 + 8 + v*40
      val wake = 6 + Math.floorMod(phase-v*1364-6,6)
      assertEquals(m.cpu.x,1)
      assertEquals(m.cpu.pc,0x8003+prefix)
      assertEquals(m.read(0x213d),v)
      assertEquals(m.read(0x213c),(wake+12+54+26)/4,s"pal=$pal v=$v prefix=$prefix")
  }

  test("WAI defers IRQ sampling on the first idle after HDMA returns the bus") {
    for h <- 275 to 280 do
      val b = rom()
      Array(0xcb,0xad,0x37,0x21,0xdb).map(_.toByte).copyToArray(b)
      val m = new Machine(Cartridge.parse(b))
      m.wram(0x100) = 1
      m.wram(0x101) = 15
      Seq(0,0,0,1,0x7e).zipWithIndex.foreach((v,i) => m.write(0x4300+i,v))
      m.write(0x420c,1)
      m.write(0x4207,h & 255)
      m.write(0x4208,1)
      m.write(0x4200,16)
      m.frame(false)
      // First idle at 194, plus setup (24) and refresh (40). The
      // request at 1104 takes the bus at 1110, aligns for 2, uses
      // 3 slots, then aligns to 1140. IRQ is sampled at 1146.
      val dot = (1146+12+26)/4
      assertEquals(m.read(0x213c) | ((m.read(0x213c)&1)<<8),dot,s"H=$h")
      assertEquals(m.ppu.r(0),15)
  }

  test("HDMA interrupting INX delays the timer IRQ until the following INX") {
    val b = rom()
    b(0) = 0x58 // CLI followed by two-cycle INX instructions
    java.util.Arrays.fill(b,1,100,0xe8.toByte)
    b(0x7ffe) = 0x70
    b(0x7fff) = 0x80.toByte
    b(0x70) = 0xdb.toByte
    val m = new Machine(Cartridge.parse(b))
    m.wram(0x100) = 1
    m.wram(0x101) = 15
    Seq(0,0,0,1,0x7e).zipWithIndex.foreach((v,i) => m.write(0x4300+i,v))
    m.write(0x420c,1)
    m.write(0x4207,22) // H=278, during the first transfer
    m.write(0x4208,1)
    m.write(0x4200,16)
    m.frame(false)
    // Fetch 61 starts at 186 + 24 (setup) + 40 (refresh) + 61*14 = 1104.
    // Its idle cycle resumes after HDMA. Fetch 62 precedes the IRQ handler.
    assertEquals(m.cpu.x,62)
    assertEquals(m.read(0x1fe),63)
    assertEquals(m.cpu.pc,0x8071)
  }

  test("5A22 samples Super FX IRQ before the final SFR read acknowledges it") {
    val b = rom()
    b(0x7fd6) = 0x13
    // CLI delays IRQ recognition until LDA $3031. Its last read clears IRQ.
    Seq(0x58,0xad,0x31,0x30,0xe8,0xdb).zipWithIndex.foreach((v,i) => b(i) = v.toByte)
    b(0x7ffe) = 0x40
    b(0x7fff) = 0x80.toByte
    b(0x40) = 0xc8.toByte // INY, STP
    b(0x41) = 0xdb.toByte
    val m = new Machine(Cartridge.parse(b))
    m.write(0x310f,0)
    m.write(0x301f,0)
    m.expansion.run(20)
    assert(m.expansion.irq)
    m.frame(false)
    assert(!m.expansion.irq)
    assertEquals(m.cpu.a & 128,128)
    assertEquals((m.cpu.x,m.cpu.y),(0,1))
    assertEquals(m.read(0x1fe),4)
  }

  test("5A22 samples SA-1 IRQ before a final write enables or acknowledges it") {
    for clear <- Seq(false,true) do
      val b = rom()
      b(0x7fd5) = 0x23
      b(0x7fd6) = 0x35
      // LDA #$80, CLI, STA $2201 or $2202, INX, STP
      Seq(0xa9,128,0x58,0x8d,if clear then 2 else 1,0x22,0xe8,0xdb)
        .zipWithIndex.foreach((v,i) => b(i) = v.toByte)
      b(0x7ffe) = 0x40
      b(0x7fff) = 0x80.toByte
      b(0x40) = 0xc8.toByte
      b(0x41) = 0xdb.toByte
      val m = new Machine(Cartridge.parse(b))
      m.expansion.asInstanceOf[Sa1].write(0x2209,128)
      if clear then m.write(0x2201,128)
      assertEquals(m.expansion.irq,clear)
      m.frame(false)
      assertEquals(m.expansion.irq,!clear)
      assertEquals(m.cpu.y,1)
      assertEquals(m.cpu.x,if clear then 0 else 1)
      assertEquals(m.read(0x1fe),if clear then 6 else 7)
  }

  test("SA-1 FastROM stalls even I-RAM code only during high-bank CPU ROM reads") {
    for fast <- Seq(false,true); addr <- Seq(0x008000,0x808000,0xbf8000,0xc00000,0xffffff,0x800000,0x806000) do
      val m = board(0x23,0x35)
      val s = m.expansion.asInstanceOf[Sa1]
      m.write(0x420d,if fast then 1 else 0)
      s.write(0x222a,1)
      for i <- 0 until 32 do s.write(i,0xe8) // INX
      m.write(0x2200,0)
      val paused = fast && addr >= 0x808000
      for _ <- 1 to 4 do
        val value = m.read(addr)
        if addr == 0x808000 || addr == 0xc00000 then assertEquals(value,0x78)
      assertEquals(s.cpu.x,if paused then 0 else 8,f"fast=$fast addr=$addr%06x")
      if paused then
        assertEquals(s.read(0x2302),6)
        m.write(0x420d,0)
        m.read(addr)
        assertEquals(s.cpu.x,4)
  }

  test("SA-1 FastROM preserves partially executed CPU cycles and releases ROM immediately") {
    val m = board(0x23,0x35)
    val s = m.expansion.asInstanceOf[Sa1]
    m.write(0x420d,1)
    m.write(0x2204,0x80)
    m.write(0x2200,0)
    s.run(1) // SEI, three master clocks left
    m.read(0x808000)
    s.run(3)
    assertEquals(s.cpu.pc,0x8001)
    m.read(0xc00000)
    s.run(4) // CLC, no stale ROM conflict
    s.run(1)
    assertEquals(s.cpu.pc,0x8003)
  }

  test("SA-1 FastROM DMA from high and low mirrors leaves the same I-RAM execution time") {
    def trace(bank: Int): Int =
      val b = rom()
      b(0x7fd5) = 0x23
      b(0x7fd6) = 0x35
      // Start DMA, then halt the coprocessor so its counter is observable.
      Seq(0xa9,1,0x8d,0x0b,0x42,0xa9,64,0x8d,0,0x22,0xdb)
        .zipWithIndex.foreach((v,i) => b(i) = v.toByte)
      val m = new Machine(Cartridge.parse(b))
      val s = m.expansion.asInstanceOf[Sa1]
      m.write(0x420d,1)
      Seq(0,0x80,0,0x80,bank,128,0).zipWithIndex.foreach((v,i) => m.write(0x4300+i,v))
      s.write(0x222a,1)
      Seq(0xe8,0x80,0xfd).zipWithIndex.foreach((v,i) => s.write(i,v))
      m.write(0x2200,0)
      m.frame(false)
      assertEquals(m.read(0x7e0000),0xa9)
      assert(s.cpu.x >= 100)
      s.cpu.x
    assertEquals(trace(0x80),trace(0))
  }

  test("SA-1 ROM contention expires during a scheduler slice") {
    def trace(chunk: Int) =
      val m = board(0x23,0x35)
      val s = m.expansion.asInstanceOf[Sa1]
      m.write(0x2204,0x80)
      m.write(0x2200,0)
      s.readHost(0x808000,false)
      for _ <- 0 until 17/chunk do s.run(chunk)
      s.cpu.pc
    assertEquals(trace(17),trace(1))
  }

  test("SA-1 WAI resumes after the compare even inside a long scheduler slice") {
    for mode <- Seq(1,2,3,129,130,131); split <- Seq(false,true); cross <- Seq(false,true) do
      val bytes = rom()
      bytes(0x7fd5) = 0x23
      bytes(0x7fd6) = 0x35
      // WAI / INX / LDA $2302 / STP. IRQ wakes WAI even with I set.
      Seq(0xcb,0xe8,0xad,2,0x23,0xdb).zipWithIndex.foreach((op,i) => bytes(i) = op.toByte)
      val m = new Machine(Cartridge.parse(bytes))
      val s = m.expansion.asInstanceOf[Sa1]
      m.write(0x2204,0x80)
      m.write(0x2200,0)
      s.write(0x220a,64)
      s.write(0x2210,mode)
      s.write(0x2212,5)
      s.write(0x2214,1)
      val period = if mode >= 128 then 2048 else 1364
      val target = (if (mode & 2) == 0 then 0 else period) + (if (mode & 1) == 0 then 0 else 20)
      s.run(9)
      assert(s.cpu.waiting)
      def advance(n: Int): Unit =
        if split then for _ <- 0 until n do s.run(1)
        else s.run(n)
      if cross then advance(target-9+24)
      else
        advance(target-9)
        assertEquals(s.read(0x2301) & 64,64)
        assertEquals(s.cpu.x,0)
        advance(24)
      assertEquals(s.cpu.x,1)
      assert(!s.cpu.waiting)
      assert(s.cpu.stopped)
      assertEquals(s.cpu.a,(target % period)/4+1)
  }

  test("SA-1 timer compares on reaching a dot, including zero after line rollover") {
    for (mode,period) <- Seq(0 -> 1364,128 -> 2048); both <- 1 to 3 do
      val m = board(0x23,0x35)
      val sa = m.expansion.asInstanceOf[Sa1]
      m.write(0x2200,64)
      sa.write(0x2210,mode | both)
      sa.write(0x2212,5)
      sa.write(0x2214,1)
      sa.write(0x2211,0)
      val target = (if both == 1 then 0 else period) + (if both == 2 then 0 else 20)
      sa.run(target-2)
      assertEquals(sa.read(0x2301) & 64,0)
      sa.run(2)
      assertEquals(sa.read(0x2301) & 64,64)
      assertEquals(sa.read(0x2302),if both == 2 then 0 else 5)
      sa.write(0x220b,64)
      sa.run(2)
      assertEquals(sa.read(0x2301) & 64,0)
  }

  test("SA-1 horizontal zero is not an immediate match on reset or mode change") {
    val m = board(0x23,0x35)
    val sa = m.expansion.asInstanceOf[Sa1]
    m.write(0x2200,64)
    sa.write(0x2210,129)
    sa.run(1800)
    assertEquals(sa.read(0x2301) & 64,0)
    sa.write(0x2210,1)
    sa.run(1)
    assertEquals(sa.read(0x2301) & 64,0)
    sa.run(1)
    assertEquals(sa.read(0x2302),0)
    assertEquals(sa.read(0x2304),1)
    assertEquals(sa.read(0x2301) & 64,64)
  }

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
  test("SA-1 BW-RAM protection follows the packed byte and the writing CPU") {
    val m = board(0x23,0x35)
    val s = m.expansion.asInstanceOf[Sa1]
    m.write(0x2228,0)
    m.write(0x2226,128)
    m.write(0x4000ff,0x12)
    m.write(0x400100,0x34)
    s.write(0x2225,128)
    s.write(0x61ff,15)
    s.write(0x6200,15)
    assertEquals(m.read(0x4000ff),0x12)
    assertEquals(m.read(0x400100),0x3f)
    m.write(0x2226,0)
    s.write(0x2227,128)
    s.write(0x223f,128)
    s.write(0x6003ff,3)
    m.write(0x60ff,0)
    assertEquals(m.read(0x4000ff),0xd2)
  }

  test("SA-1 type 2 alternates BRF halves by row even when the same terminal register triggers twice") {
    val m = board(0x23,0x35)
    val s = m.expansion.asInstanceOf[Sa1]
    s.write(0x2231,2)
    for i <- 0 until 16 do s.write(0x2240+i,if i < 8 then 1 else 2)
    s.write(0x2230,0xa0)
    m.write(0x2247,3) // BRF is private to the SA-1.
    assertEquals(m.read(0x3000),0)
    s.write(0x2247,1)
    s.write(0x2247,0)
    s.write(0x224f,2)
    assertEquals((0 until 6).map(i => m.read(0x3000+i)).toList,List(255,0,0,255,254,0))
    s.write(0x2230,0)
    s.write(0x2230,0xa0)
    s.write(0x224f,0)
    assertEquals(m.read(0x3000),254)
    assertEquals(m.read(0x3001),0)
  }

  test("SA-1 code feeds a 16-pixel ramp to BRF and signals the host after both rows") {
    val bytes = rom()
    bytes(0x7fd5) = 0x23
    bytes(0x7fd6) = 0x35
    // Enable CC2 at 4 bpp, write X to BRF[X], then send message 5.
    Seq(0xa9,1,0x8d,0x31,0x22,0xa9,0xa0,0x8d,0x30,0x22,
      0xa2,0,0x8a,0x9d,0x40,0x22,0xe8,0xe0,16,0xd0,0xf7,
      0xa9,5,0x8d,9,0x22,0xdb).zipWithIndex.foreach((v,i) => bytes(i) = v.toByte)
    for chunk <- Seq(1,8,1024) do
      val m = new Machine(Cartridge.parse(bytes))
      val s = m.expansion.asInstanceOf[Sa1]
      m.write(0x2204,0x80)
      m.write(0x2200,0)
      for _ <- 0 until 1024/chunk do s.run(chunk)
      assert(s.cpu.stopped)
      assertEquals(m.read(0x2300)&15,5)
      assertEquals((0 until 4).map(i => m.read(0x3000+i)).toList,List(0x55,0x33,0x55,0x33))
      assertEquals((0 until 4).map(i => m.read(0x3010+i)).toList,List(0x0f,0,0x0f,0xff))
  }

  test("SA-1 type 2 converts two tiles into aligned I-RAM and host DMA sends all planes to VRAM") {
    for (depth,mode) <- Seq((2,2),(4,1),(8,0)) do
      val m = board(0x23,0x35)
      val s = m.expansion.asInstanceOf[Sa1]
      val size = 16*depth
      val base = 2048-size
      s.write(0x2230,0xa0)
      s.write(0x2231,mode)
      s.write(0x2235,255)
      s.write(0x2236,7)
      def pixel(y: Int,x: Int) = (y*73+x*39+17) & 255
      for y <- 0 until 16; x <- 0 until 8 do
        s.write(0x2240+(y%2)*8+x,pixel(y,x))
      m.write(0x2115,128)
      m.write(0x2116,0)
      m.write(0x2117,0)
      Seq(1,0x18,base&255,0x30+(base>>8),0,size,0).zipWithIndex.foreach((v,i) => m.write(0x4300+i,v))
      m.write(0x420b,1)
      // Reconstruct individual pixels from the SNES tile layout.
      for y <- 0 until 16; x <- 0 until 8 do
        var actual = 0
        for plane <- 0 until depth do
          val word = m.ppu.vram((y/8)*4*depth+(plane/2)*8+y%8)
          actual |= ((word >> (7-x+8*(plane%2))) & 1) << plane
        assertEquals(actual,pixel(y,x) & ((1<<depth)-1),s"depth=$depth x=$x y=$y")
      val second = m.read(0x3000+base+2)
      for x <- 0 until 8 do s.write(0x2240+x,1)
      assertEquals(m.read(0x3000+base),255)
      assertEquals(m.read(0x3000+base+1),0)
      assertEquals(m.read(0x3000+base+2),second)
  }

  test("SA-1 local linear BW-RAM extends through 5F without exposing LoROM aliases to the host") {
    val m = board(0x23,0x35)
    val s = m.expansion.asInstanceOf[Sa1]
    s.write(0x2227,128)
    for bank <- 0x50 to 0x5f do
      s.write((bank << 16) | 0x0123,bank)
      assertEquals(m.read(0x400123),bank)
      s.write(0x001000,0x99)
      assertEquals(s.read((bank << 16) | 0x8123),bank)
    for bank <- 0x50 to 0x7d; low <- Seq(0x0123,0x8123) do
      val addr = (bank << 16) | low
      m.write(addr,0xa6)
      assertEquals(m.read(addr),0xa6)
      assertEquals(m.read(0x400123),0x5f)
    m.write(0x7e0123,0xdb)
    assertEquals(m.read(0x0123),0xdb)
  }

  test("SA-1 boards without BW-RAM leave the two linear read buses independent") {
    val b = rom()
    b(0x7fd5) = 0x23
    b(0x7fd6) = 0x33
    b(0x7fd8) = 0
    val m = new Machine(Cartridge.parse(b))
    val s = m.expansion.asInstanceOf[Sa1]
    for addr <- Seq(0x006000,0xbf7fff,0x400000,0x4fffff) do
      m.write(addr,0x36)
      s.write(addr,0x79)
      assertEquals(m.read(addr),0x36)
      assertEquals(s.read(addr),0x79)
  }

  test("SA-1 variable-bit reads align ROM addresses and mirror unmapped regions to bank zero") {
    val b = rom().padTo(0x200000,0.toByte)
    b(0x7fd7) = 11
    b(0x7fe) = 0x12
    b(0x7ff) = 0x13
    b(0x800) = 0x14
    b(0x230c) = 0x23
    b(0x6000) = 0x61
    b(0x6001) = 0x62
    b(0x7ffe) = 0x56
    b(0x7fff) = 0x67
    b(0x8000) = 0xaa.toByte
    b(0x8001) = 0xbb.toByte
    b(0x108000) = 0x45
    b(0x7fd5) = 0x23
    b(0x7fd6) = 0x35
    b(0x7fd8) = 5
    val m = new Machine(Cartridge.parse(b))
    val s = m.expansion.asInstanceOf[Sa1]
    s.write(0x222a,255)
    s.write(0x7ff,0x12)
    s.write(0,0x34)
    s.write(0x30c,0x56)
    m.write(0x2226,128)
    m.write(0x406000,0xab)
    m.write(0x407fff,0xcd)
    s.write(0x2225,0x80)
    def stream(addr: Int,shift: Int = 0): Int =
      s.write(0x2259,addr & 255)
      s.write(0x225a,(addr >> 8) & 255)
      s.write(0x225b,addr >> 16)
      if shift != 0 then s.write(0x2258,shift)
      s.read(0x230c) | (s.read(0x230d) << 8)
    assertEquals(stream(0x0007ff),0x1312)
    assertEquals(stream(0x0007ff,4),0x4131)
    assertEquals(stream(0x00230c),0x0023)
    for addr <- Seq(0x500000,0x600000,0x418001) do assertEquals(stream(addr),0x1878)
    assertEquals(stream(0x7fffff),0x6756)
    assertEquals(stream(0x806001),0x6261)
    assertEquals(stream(0x007fff,8),0x7867)
    assertEquals(stream(0x018001),0xbbaa)
    assertEquals(stream(0xc08001),0xbbaa)
    assertEquals(stream(0xffffff,8),0x7800)
    m.write(0x2220,0x81)
    assertEquals(stream(0x018001),0x45)
  }

  test("SA-1 variable-bit manual and automatic shifts cover all widths and reset on reload") {
    val b = rom()
    b(0x7fd5) = 0x23
    b(0x7fd6) = 0x35
    for i <- 0 until 64 do b(256+i) = (i*73+17).toByte
    val s = new Machine(Cartridge.parse(b)).expansion.asInstanceOf[Sa1]
    s.write(0x2259,1)
    s.write(0x225a,0x81)
    for width <- 1 to 16; auto <- Seq(true,false) do
      s.write(0x225b,0)
      for step <- 0 to 20 do
        if step == 1 || (!auto && step > 1) then
          s.write(0x2258,(width & 15) | (if auto then 128 else 0))
        val expected = (0 until 16).map { i =>
          val bit = step*width+i
          ((b(256+bit/8) >> (bit%8)) & 1) << i
        }.sum
        def word = s.read(0x230c) | (s.read(0x230d) << 8)
        assertEquals(s.read(0x230c),expected & 255)
        assertEquals(word,expected)
        if !auto || step == 0 then assertEquals(word,expected)
  }

  test("SA-1 packed pixels mirror across banks 60-7f in both formats") {
    val s = board(0x23,0x35).expansion.asInstanceOf[Sa1]
    s.write(0x2227,128)
    for format <- Seq(0,128) do
      s.write(0x223f,format)
      s.write(0x600000,1)
      s.write(0x600001,3)
      assertEquals(s.read(0x700000),1)
      s.write(0x7fffff,2)
      assertEquals(s.read(0x600001),3)
      assertEquals(s.read(0x6fffff),2)
  }

  test("SA-1 type 1 conversion follows the host BW-RAM window without changing the save") {
    for (depth,format) <- Seq((2,2),(4,1),(8,0)) do
      val b = rom()
      b(0x7fd5) = 0x23
      b(0x7fd6) = 0x35
      b(0x7fd8) = 5
      val m = new Machine(Cartridge.parse(b))
      val s = m.expansion.asInstanceOf[Sa1]
      m.write(0x2226,128)
      m.write(0x2224,2)
      m.write(0x006000,1)
      m.write(0x806000+depth,2)
      assertEquals(m.read(0x404000),1)
      assertEquals(m.read(0x400000),0)
      val packed = m.cart.ram.clone()
      s.write(0x2230,0xb1)
      m.write(0x2231,4 | format)
      m.write(0x2233,0x40)
      m.write(0x2234,0x40)
      m.write(0x2236,1)
      def transfer(bank: Int): Unit =
        Seq(0,0x80,0,0x60,bank,16*depth,0).zipWithIndex.foreach((v,i) => m.write(0x4300+i,v))
        m.write(0x420b,1)
      val expected = Vector.tabulate(16*depth)(i => if i == 0 || i == 8*depth+1 then 128 else 0)
      for bank <- Seq(0,0xbf) do
        assertEquals(m.read((bank << 16) | 0x6000),1)
        transfer(bank)
        val end = if bank == 0 then 16*depth else 32*depth
        assertEquals(m.wram.slice(end-16*depth,end).map(_ & 255).toVector,expected)
      m.write(0x2231,128)
      transfer(0)
      assertEquals(m.wram.slice(32*depth,48*depth).toVector,packed.slice(0x4000,0x4000+16*depth).toVector)
      val dir = Files.createTempDirectory("scsnes-sa1-window")
      val file = dir.resolve(m.cart.id+".srm")
      try
        m.cart.save(dir)
        val restored = Cartridge.parse(b)
        restored.restore(dir)
        assert(java.util.Arrays.equals(restored.ram,packed))
      finally
        Files.deleteIfExists(file)
        Files.deleteIfExists(dir)
  }

  test("SA-1 type 1 DMA snapshots a full planar tile at each tile boundary") {
    for (d,mode) <- Seq((2,2),(4,1),(8,0)) do
      val m = board(0x23,0x35)
      val s = m.expansion.asInstanceOf[Sa1]
      m.write(0x2226,128)
      for i <- 0 until 16*d do m.write(0x400000+i,0)
      m.write(0x400000,1)
      m.write(0x400000+15*d-1,128)
      m.write(0x400000+d,2)
      s.write(0x2230,0xb1)
      m.write(0x2231,4 | mode)
      m.write(0x2234,0x40)
      m.write(0x2236,1)
      assertEquals(s.readHost(0x400000,true),128)
      assertEquals(m.read(0x3100+8*d-1),1)
      m.write(0x400000+15*d-1,0)
      assertEquals(s.readHost(0x400000+8*d-1,true),1)
      assertEquals(s.readHost(0x400000+8*d,true),0)
      assertEquals(s.readHost(0x400001+8*d,true),128)
      Seq(0,0x80,0,0,0x40,16*d,0).zipWithIndex.foreach((v,i) => m.write(0x4300+i,v))
      m.write(0x420b,1)
      val expected = Vector.tabulate(16*d)(i => if i == 0 || i == 8*d+1 then 128 else 0)
      assertEquals(m.wram.take(16*d).map(_ & 255).toVector,expected)
      m.write(0x2231,128)
      assertEquals(s.readHost(0x400000,true),1)
  }

  test("SA-1 private ports preserve each bus and ignore host bitstream reads") {
    val m = board(0x23,0x35)
    val s = m.expansion.asInstanceOf[Sa1]
    s.write(0x222a,1)
    s.write(0,0x21)
    s.write(1,0x43)
    s.write(0x225b,0)
    s.write(0x2258,0x84)
    m.write(0x100,0xa5)
    assertEquals(m.read(0x80230d),0xa5)
    assertEquals(s.read(0x230c),0x87)
    assertEquals(s.read(0x2300),0x87)
    for i <- 1 to 14 do assertEquals(m.read(0x2300+i),0xa5)
    assertEquals(s.read(0x230d),0xb1)
    assertEquals(s.read(0x230c),0x18)
  }

  test("SA-1 code can start DMA, wait for its interrupt and forward the final byte") {
    val bytes = rom()
    bytes(0x7fd5) = 0x23
    bytes(0x7fd6) = 0x35
    // STA $2236 / WAI / LDA $3007 / STA $2209 / STP
    Seq(0x8d,0x36,0x22,0xcb,0xad,7,0x30,0x8d,9,0x22,0xdb).zipWithIndex.foreach {
      (op,i) => bytes(i) = op.toByte
    }
    val m = new Machine(Cartridge.parse(bytes))
    val s = m.expansion.asInstanceOf[Sa1]
    m.write(0x2204,0x80)
    m.write(0x2200,0)
    s.write(0x2227,128)
    s.write(0x400007,0x0d)
    s.write(0x220a,32)
    s.write(0x2230,0x81)
    s.write(0x2238,8)
    s.run(39)
    assert(s.cpu.waiting)
    assertEquals(s.read(7),0)
    s.run(1)
    assertEquals(s.read(7),13)
    s.run(64)
    assert(s.cpu.stopped)
    assertEquals(m.read(0x2300) & 15,13)
  }

  test("SA-1 DPrio overlaps ROM execution only for CPU-priority RAM transfers") {
    for route <- Seq(0,1,4,6); priority <- Seq(0,64); split <- Seq(false,true) do
      val m = board(0x23,0x35)
      val s = m.expansion.asInstanceOf[Sa1]
      m.write(0x2204,0x80)
      m.write(0x2200,0)
      s.write(0x2230,128 | priority | route)
      s.write(0x2238,8)
      s.write(if (route & 4) == 0 then 0x2236 else 0x2237,0)
      val duration = if route == 0 then 16 else 32
      def advance(n: Int): Unit =
        if split then for _ <- 0 until n do s.run(1)
        else s.run(n)
      advance(4)
      val overlap = priority == 0 && (route == 1 || route == 6)
      assertEquals(s.cpu.pc,if overlap then 0x8001 else 0x8000)
      advance(duration-5)
      assertEquals(s.read(0x2301) & 32,0)
      advance(1)
      assertEquals(s.read(0x2301) & 32,32)
      if !overlap then
        assertEquals(s.cpu.pc,0x8000)
        advance(1)
        assertEquals(s.cpu.pc,0x8001)
  }

  test("SA-1 ROM DMA advances on host bus cycles and waits for shared RAM") {
    for external <- Seq(false,true) do
      val m = board(0x23,0x35)
      val s = m.expansion.asInstanceOf[Sa1]
      m.write(0x2200,64)
      val dest = if external then 0x400000 else 0x3000
      val cost = if external then 4 else 2
      m.read(dest)
      s.write(0x2230,if external then 0xc4 else 0xc0)
      s.write(0x2233,0x80)
      s.write(0x2238,3)
      s.write(if external then 0x2237 else 0x2236,0)
      s.run(cost)
      assertEquals(s.read(dest),0)
      s.run(4)
      assertEquals(s.read(dest),0x78)
      assertEquals(s.read(dest+1),0)
      m.read(0x7e0000)
      assertEquals(s.read(dest+1),0x18)
      assertEquals(s.read(dest+2),0xfb)
      assertEquals(s.read(0x2301) & 32,32)
  }

  test("SA-1 normal DMA exposes each byte on its own clock and signals only at completion") {
    val m = board(0x23,0x35)
    val s = m.expansion.asInstanceOf[Sa1]
    m.write(0x2200,64)
    s.write(0x2227,128)
    s.write(0x400000,0x55)
    s.write(0x400001,0xaa)
    s.write(0x2230,0xc1)
    s.write(0x2238,2)
    s.write(0x2236,0)
    s.run(3)
    assertEquals(s.read(0),0)
    s.run(1)
    assertEquals(s.read(0),0x55)
    s.run(3)
    assertEquals(s.read(1),0)
    assertEquals(s.read(0x2301) & 32,0)
    s.run(1)
    assertEquals(s.read(1),0xaa)
    assertEquals(s.read(0x2301) & 32,32)
    s.write(0x220b,32)
    s.write(0x2230,0xc6)
    s.write(0x2232,0)
    s.write(0x2235,4)
    s.write(0x2238,2)
    s.write(0x2237,0x40)
    s.run(4)
    assertEquals(s.read(0x400004),0x55)
    s.write(0x2230,0)
    s.run(32)
    assertEquals(s.read(0x2301) & 32,0)
    assertEquals(s.read(0x400005),0)
  }

  test("SA-1 multiplication settles after five cycles even across split clock slices") {
    val s = board(0x23,0x35).expansion.asInstanceOf[Sa1]
    s.write(0x2251,7)
    for factor <- Seq(3,9) do
      val previous = s.read(0x2306)
      s.write(0x2253,factor)
      s.write(0x2254,0)
      s.write(0x2253,0xff)
      for _ <- 1 to 9 do
        s.run(1)
        assertEquals(s.read(0x2306),previous)
      s.run(1)
      assertEquals(s.read(0x2306),7*factor)
    s.write(0x2254,0)
    s.write(0x2250,2)
    s.run(10)
    assertEquals(s.read(0x2306),0)
  }

  test("SA-1 STA to LDA needs a NOP for settled product in uncontended I-RAM") {
    for delay <- 0 to 2; slice <- Seq(1,128) do
      val m = board(0x23,0x35)
      val s = m.expansion.asInstanceOf[Sa1]
      s.write(0x222a,1)
      s.write(0x2251,7)
      s.write(0x2253,6)
      val code = Seq(0x8d,0x54,0x22) ++ Seq.fill(delay)(0xea) ++
        Seq(0xad,6,0x23,0x85,0x80,0xad,6,0x23,0x85,0x81,0xdb)
      code.zipWithIndex.foreach((v,i) => s.write(i,v))
      m.write(0x2200,0)
      for _ <- 1 to 128/slice do s.run(slice)
      assert(s.cpu.stopped)
      assertEquals(s.read(0x80),if delay == 0 then 0 else 42)
      assertEquals(s.read(0x81),42)
  }

  test("SA-1 division matches hardware quotient and remainder through an I-RAM program") {
    // SnesLab SA-1 Hardware Behavior, Arithmetic Control, settled reads.
    val vectors = Seq(
      (0x87f8,0xfffb,0,0x7808), (0x8000,0x8000,0xffff,0),
      (0x8000,0x492a,0xffff,0x36d6), (0x8000,0x0101,0xff81,0x81),
      (0x53fe,0x37,0x186,0x34), (0x87f8,0,1,0x7808),
      (0x80f8,0,1,0x7f08), (0x8000,0,1,0x8000))
    for (a,b,q,r) <- vectors do
      val m = board(0x23,0x35)
      val sa = m.expansion.asInstanceOf[Sa1]
      m.write(0x2229,1)
      // Enable shared writes, select division, switch to 16-bit A,
      // write operands, wait, then copy both results to shared RAM.
      val program = Seq(0xa9,1,0x8d,0x2a,0x22,0x8d,0x50,0x22,0x18,0xfb,0xc2,0x20,
        0xa9,a & 255,a >> 8,0x8d,0x51,0x22,0xa9,b & 255,b >> 8,0x8d,0x53,0x22,
        0xea,0xea,0xea,0xad,6,0x23,0x85,0x80,0xad,8,0x23,0x85,0x82,0xdb)
      program.zipWithIndex.foreach((v,i) => m.write(0x3000+i,v))
      m.write(0x2200,0)
      sa.run(512)
      assert(sa.cpu.stopped)
      def word(addr: Int) = m.read(addr) | (m.read(addr+1) << 8)
      assertEquals((word(0x3080),word(0x3082)),(q,r),f"a=$a%04x b=$b%04x")
  }

  test("SA-1 zero divisor preserves the dividend magnitude and clears both operands") {
    val s = board(0x23,0x35).expansion.asInstanceOf[Sa1]
    s.write(0x2250,1)
    for a <- Seq(1,0x7fff,0x8000,0xffff) do
      s.write(0x2251,a & 255)
      s.write(0x2252,a >> 8)
      s.write(0x2253,0)
      s.write(0x2254,0)
      def word(addr: Int) = s.read(addr) | (s.read(addr+1) << 8)
      assertEquals(word(0x2306),if a >= 32768 then 1 else 65535)
      assertEquals(word(0x2308),math.abs(a.toShort.toInt))
      s.write(0x2253,7)
      s.write(0x2254,0)
      assertEquals((word(0x2306),word(0x2308)),(0,0))
  }

  test("SA-1 cumulative multiplication wraps at signed 40-bit boundaries in both control modes") {
    for mode <- Seq(2,3); factor <- Seq(-32768,32767) do
      val s = board(0x23,0x35).expansion.asInstanceOf[Sa1]
      def result = (0 until 5).foldLeft(0L)((v,i) => v | (s.read(0x2306+i).toLong << (8*i)))
      s.write(0x2250,mode)
      s.write(0x2251,0)
      s.write(0x2252,128)
      val delta = -32768L*factor
      val crossing = if factor < 0 then 512 else 513
      for n <- 1 to crossing+1 do
        s.write(0x2253,factor & 255)
        s.write(0x2254,(factor >> 8) & 255)
        assertEquals(result,(n*delta) & 0xffffffffffL)
        assertEquals(s.read(0x230b),if n == crossing then 128 else 0)
      s.write(0x2250,mode)
      assertEquals(result,0L)
  }

  test("SA-1 signed arithmetic, packed pixels, DMA and bitstream") {
    val m = board(0x23,0x35)
    val s = m.expansion.asInstanceOf[Sa1]
    def set(base: Int,bytes: Int*): Unit = bytes.zipWithIndex.foreach((v,i) => s.write(base+i,v))
    def result = (0 to 3).map(i => s.read(0x2306+i) << (8*i)).reduce(_ | _)
    set(0x2250,0,0xf9,255,3,0)
    s.run(10)
    assertEquals(result,-21)
    set(0x2250,1,0xf9,255,3,0)
    assertEquals(result,0x0001fffe)
    s.write(0x2227,128)
    set(0x600000,1,2,3,4)
    assertEquals(m.read(0x400000),0x21)
    s.write(0x223f,128)
    assertEquals(s.read(0x600002),2)
    m.write(0x2200,64)
    set(0x2238,2,0)
    set(0x2230,0x81,0,0,0,0x40,0,0)
    s.run(24)
    assertEquals(m.read(0x3001),0x43)
    assertEquals(s.read(0x2301) & 32,32)
    set(0x2258,0x84,0,0,0)
    assertEquals(s.read(0x230c),0x78)
    assertEquals(s.read(0x230d),0x18)
    assertEquals(s.read(0x230c),0x78)
  }
  test("Super FX C0N, CA and CB boards decode host ROM and RAM independently of DMA") {
    import GsuBoard.*
    assertEquals(identify("3857b5294ea8f7468849437bb2d8271564e8a0ff30774622e9c872bcbd53a84d"),C0N)
    assertEquals(identify("bd763c1a56365c244be92e6cffefd318780a2a19eda7d5baf1c6d5bd6c1b3e06"),CB)
    for pcb <- GsuBoard.values do
      val image = rom()
      image(0x7fd6) = 0x15
      image(0x7fda) = 0x33
      image(0x7fbd) = 7
      val cart = Cartridge.parse(image)
      val g = new SuperFx(cart,pcb)
      g.writeHost(0x700000,0x12)
      g.writeHost(0x710000,0x34)
      for dma <- Seq(false,true); bank <- 0 to 255; lo <- Seq(0,0x5fff,0x6000,0x7fff,0x8000,0xffff) do
        def banks(start: Int,end: Int) = bank >= start && bank <= end
        val low = banks(0,63) || banks(128,191)
        val window = low && lo >= 0x6000 && lo < 0x8000 && pcb != C0N
        val ram = pcb match
          case C0N => banks(96,125) || banks(224,255)
          case CA => banks(112,113) || banks(240,241)
          case CB => banks(112,113)
        val mapped = pcb match
          case C0N => (banks(0,31) || banks(128,159)) && lo >= 0x8000
          case CA => (low && lo >= 0x8000) || banks(64,95) || banks(192,223)
          case CB => (bank < 64 && lo >= 0x8000) || banks(64,95)
        val addr = bank*65536+lo
        val expected =
          if window then cart.ram(lo-0x6000) & 255
          else if ram then cart.ram(addr & 0x1ffff) & 255
          else if mapped then image(if low then (bank%2)*32768+lo-32768 else lo) & 255
          else -1
        assertEquals(g.readHost(addr,dma),expected,f"$pcb bank=$bank%02x lo=$lo%04x")
      assertEquals(g.readHost(0x700000,false),0x12)
      assertEquals(g.readHost(0x710000,false),0x34)
  }

  test("Super FX RAM ownership follows GO and RAN independently of ROM ownership") {
    for pcb <- GsuBoard.values; dma <- Seq(false,true) do
      val g = new SuperFx(board(0x20,0x15).cart,pcb)
      val addresses = pcb match
        case GsuBoard.C0N => Seq(0x600012,0x700012,0xff0012)
        case GsuBoard.CA => Seq(0x6012,0xbf6012,0x700012,0xf00012)
        case GsuBoard.CB => Seq(0x6012,0xbf6012,0x700012)
      for addr <- addresses; mode <- Seq(8,24) do
        g.writeHost(0x303a,mode)
        g.writeHost(addr,0x42)
        assertEquals(g.readHost(addr,dma),0x42)
        g.writeHost(0x301f,0)
        assertEquals(g.readHost(addr,dma),-1)
        g.writeHost(addr,0x77)
        assertEquals(g.readHost(0x8000,dma),if mode == 8 then 0x78 else 0)
        g.writeHost(0x303a,mode & ~8)
        assertEquals(g.readHost(addr,dma),0x42)
        g.writeHost(addr,0x56)
        g.writeHost(0x303a,mode)
        g.writeHost(0x3030,0)
        assertEquals(g.readHost(addr,dma),0x56)
  }

  test("Super FX locked RAM returns the CPU bus and DMA transfers the prefetched opcode") {
    for locked <- Seq(false,true) do
      val b = rom()
      b(0x7fd6) = 0x15
      Seq(0xa9,1,0x8d,0x0b,0x42,0xdb).zipWithIndex.foreach((v,i) => b(i) = v.toByte)
      val m = new Machine(Cartridge.parse(b))
      m.write(0x700000,0x45)
      m.write(0x303a,if locked then 8 else 0)
      m.write(0x301f,0x80) // GSU waits for ROM
      m.write(0x7e0001,0x93)
      assertEquals(m.read(0x6000),if locked then 0x93 else 0x45)
      Seq(0,0x80,0,0,0x70,1,0).zipWithIndex.foreach((v,i) => m.write(0x4300+i,v))
      m.frame(false)
      assertEquals(m.read(0x7e0000),if locked then 0xdb else 0x45)
  }

  test("Super FX RAM accepts reverse DMA only after STOP or RAN release") {
    for running <- Seq(false,true); ran <- Seq(false,true) do
      val b = rom()
      b(0x7fd6) = 0x15
      Seq(0xa9,1,0x8d,0x0b,0x42,0xdb).zipWithIndex.foreach((v,i) => b(i) = v.toByte)
      val m = new Machine(Cartridge.parse(b))
      m.write(0x7e0000,0x5a)
      m.write(0x700000,0x12)
      m.write(0x303a,if ran then 8 else 0)
      if running then m.write(0x301f,0x80)
      Seq(128,0x80,0,0x60,0x80,1,0).zipWithIndex.foreach((v,i) => m.write(0x4300+i,v))
      m.frame(false)
      m.write(0x3030,0)
      assertEquals(m.read(0x700000),if running && ran then 0x12 else 0x5a)
  }

  test("Super FX unmapped banks cannot corrupt game RAM or reveal plain LoROM data") {
    val m = board(0x20,0x15)
    m.write(0x700012,0xa5)
    for bank <- Seq(0x60,0x6f,0x72,0x7d,0xe0,0xef,0xf2,0xff); lo <- Seq(0x12,0x8012) do
      val addr = (bank << 16) | lo
      m.write(addr,0x37)
      m.write(0x7e0000,0x69)
      assertEquals(m.read(addr),0x69)
      assertEquals(m.read(0x700012),0xa5)
    assertEquals(m.read(0xf00012),0xa5)
    assertEquals(m.read(0xbf6012),0xa5)
  }

  test("Super FX host register pairs commit the last shared low byte on high writes") {
    val m = board(0x20,0x13)
    for n <- 0 until 14 do
      val addr = 0x3000+2*n
      m.write(addr,0x55)
      m.write(addr+1,0xaa)
      m.write(addr,0x33)
      assertEquals(m.read(addr),0x55)
      m.write(0xbf3400+2*((n+1)%14),n+1)
      m.write(0x3039,1)
      assertEquals(m.read(addr+1),0xaa)
      m.write(addr+1,0x42)
      assertEquals(m.read(addr),n+1)
      assertEquals(m.read(addr+1),0x42)
  }

  test("Super FX R14 and R15 defer ROM fetch and execution until their high bytes arrive") {
    for speed <- 0 to 1 do
      val m = board(0x20,0x13)
      m.write(0x3039,speed)
      m.write(0x303a,16)
      m.write(0x301c,2)
      assertEquals(m.read(0x3030) & 64,0)
      m.write(0x3430,0)
      m.write(0x341d,0)
      m.expansion.run(5-speed)
      assertEquals(m.read(0x3030) & 64,64)
      m.write(0x301c,3)
      m.expansion.run(1)
      assertEquals(m.read(0x3030) & 64,0)
      assertEquals(m.read(0x301c),2)
      Seq(0xef,0).zipWithIndex.foreach((op,i) => m.write(0x3104+i,op))
      m.write(0x310f,0)
      m.write(0x301e,4)
      assertEquals(m.read(0x301e),0)
      assertEquals(m.read(0x3030) & 32,0)
      m.write(0x341f,0)
      m.expansion.run(32)
      assert(m.expansion.irq)
      assertEquals(m.read(0x3000),0xfb)
  }

  private def setGsuWord(m: Machine,addr: Int,value: Int): Unit =
    m.write(addr,value & 255)
    m.write(addr+1,value >> 8)

  test("Super FX receives mixed 8-bit and 16-bit 65C816 stores before executing cached code") {
    val b = rom()
    b(0x7fd6) = 0x13
    val code = Seq(
      0x18,0xfb,0xc2,0x20,                        // native mode, 16-bit A
      0xa9,0x34,0x12,0x8d,0,0x30,                // R0 = $1234
      0xe2,0x20,0xa9,0x78,0x8d,0,0x30,           // stage $78
      0xad,0,0x30,0x85,0x20,                     // read committed R0 low
      0xa9,0x56,0x8d,3,0x34,                     // commit R1 through the mirror
      0xc2,0x20,0xa9,0,0,0x8d,0x1e,0x30,0xdb)   // R15 = 0, GO
    code.zipWithIndex.foreach((v,i) => b(i) = v.toByte)
    val m = new Machine(Cartridge.parse(b))
    Seq(0xd0,0xd1,0).padTo(16,0).zipWithIndex.foreach((v,i) => m.write(0x3100+i,v))
    m.frame(false)
    assert(m.cpu.stopped && m.expansion.irq)
    assertEquals(m.read(0x20),0x34)
    assertEquals(m.read(0x3000) | (m.read(0x3001)<<8),0x1235)
    assertEquals(m.read(0x3002) | (m.read(0x3003)<<8),0x5679)
  }

  test("Super FX unused ports cannot change registers, start execution or acknowledge STOP") {
    for base <- Seq(0x003000,0xbf3400) do
      val m = board(0x20,0x13)
      m.write(base,0x5a)
      m.write(base+1,0)
      m.write(base+0x34,3)
      for addr <- (0x3020 to 0x302f) ++ (0x3040 to 0x30ff) ++ (0x3300 to 0x33ff) ++
          (0x3420 to 0x342f) ++ (0x3440 to 0x34ff) do
        m.write(addr,0xff)
        assertEquals(m.read(addr),0,f"port=$addr%04x")
      assertEquals(m.read(0x3000),0x5a)
      assertEquals(m.read(0x3034),3)
      assertEquals(m.read(0x3030),0)
      m.write(0x310f,0)
      m.write(base+30,0)
      m.write(base+31,0)
      m.expansion.run(10)
      assert(m.expansion.irq)
      for addr <- Seq(0x3021,0x3071,0x3331,0x3421,0x34f1) do
        assertEquals(m.read(addr),0)
        assert(m.expansion.irq)
      assertEquals(m.read(base+0x31) & 128,128)
      assert(!m.expansion.irq)
  }

  test("Super FX GO protects register and cache contents while keeping status and SCMR available") {
    val m = board(0x20,0x13)
    setGsuWord(m,0x3000,5)
    m.write(0x3034,2)
    m.write(0x3100,0xd0) // INC R0, STOP
    m.write(0x310f,0)
    setGsuWord(m,0x301e,0)
    for port <- Seq(0x3000,0x3400,0x3034,0x3100,0x301e) do
      assertEquals(m.read(port),0)
      m.write(port,0x7f)
    m.write(0x343a,8)
    assertEquals(m.read(0x3430) & 32,32)
    assertEquals(m.read(0x343b),4)
    m.write(0x7e0000,0x62)
    assertEquals(m.read(0x700000),0x62)
    m.expansion.run(16)
    assert(m.expansion.irq)
    assertEquals(m.read(0x3400),6)
    assertEquals(m.read(0x3034),2)
    assertEquals(m.read(0x3100),0xd0)
  }

  // Timing probes observe the processor directly while its host ports are locked.
  private def gsuReg(m: Machine,n: Int): Int = m.expansion.asInstanceOf[SuperFx].register(n)

  test("Super FX cold cache and uncached ROM prefetch wait for all clocks at either CLSR speed") {
    for speed <- 0 to 1; pc <- Seq(0,0x8000); split <- Seq(false,true) do
      val image = rom()
      image(0x7fd6) = 0x13
      image(0) = 0xd0.toByte // INC R0
      image(1) = 0
      val m = new Machine(Cartridge.parse(image))
      m.write(0x3039,speed)
      m.write(0x303a,16)
      m.write(0x301f,pc >> 8)
      val cost = 6-speed
      val fetch = if pc == 0 then 16*cost else cost
      val hit = if pc == 0 then 2-speed else cost
      def run(n: Int): Unit =
        if split then for _ <- 0 until n do m.expansion.run(1)
        else m.expansion.run(n)
      run(fetch-1)
      assertEquals(gsuReg(m,15) & 255,0)
      assertEquals(m.read(0x008000),0)
      run(1)
      assertEquals(gsuReg(m,15) & 255,1)
      run(hit-1)
      assertEquals(gsuReg(m,0) & 255,0)
      run(1)
      assertEquals(gsuReg(m,0) & 255,1)
      run(hit)
      assert(m.expansion.irq)
      assertEquals(m.read(0x008000),0xd0)
  }

  test("Super FX IWT crossing a cache line waits for ROM without consuming its operands") {
    val image = rom()
    image(0x7fd6) = 0x13
    image(16) = 0x12
    image(17) = 0
    val m = new Machine(Cartridge.parse(image))
    m.write(0x310e,0xf0)
    m.write(0x310f,0x34)
    setGsuWord(m,0x301e,14)
    m.expansion.run(1024)
    assertEquals(gsuReg(m,15) & 255,15)
    assertEquals(gsuReg(m,0) & 255,0)
    m.write(0x303a,16)
    m.expansion.run(99)
    assertEquals(gsuReg(m,0) & 255,0)
    m.expansion.run(1)
    assertEquals(gsuReg(m,0),0x1234)
    m.expansion.run(2)
    assert(m.expansion.irq)
  }

  test("Super FX GETB overlaps R14 reads with cached instructions and waits for RON") {
    for speed <- 0 to 1; split <- Seq(false,true) do
      val image = rom()
      image(0x7fd6) = 0x13
      image(8) = 0x55
      val m = new Machine(Cartridge.parse(image))
      Seq(0xae,8,0xef,0).padTo(16,0).zipWithIndex.foreach((v,i) => m.write(0x3100+i,v))
      m.write(0x3039,speed)
      setGsuWord(m,0x301e,0)
      val hit = 2-speed
      m.expansion.run(3*hit)
      assertEquals(m.read(0x3030) & 64,64)
      m.expansion.run(100)
      assertEquals(gsuReg(m,0) & 255,0)
      m.write(0x303a,16)
      if split then for _ <- 0 until 5-speed do m.expansion.run(1)
      else m.expansion.run(5-speed)
      assertEquals(m.read(0x3030) & 64,64)
      assertEquals(gsuReg(m,0) & 255,0)
      m.expansion.run(1)
      assertEquals(m.read(0x3030) & 64,0)
      assertEquals(gsuReg(m,0) & 255,0x55)
      m.expansion.run(hit)
      assert(m.expansion.irq)
  }

  test("Super FX INC runs while R14 is busy and GETB waits only for the remaining clocks") {
    for speed <- 0 to 1 do
      val image = rom()
      image(0x7fd6) = 0x13
      image(8) = 0x55
      val m = new Machine(Cartridge.parse(image))
      Seq(0xae,8,0xd1,0xef,0).padTo(16,0).zipWithIndex.foreach((v,i) => m.write(0x3100+i,v))
      m.write(0x3039,speed)
      m.write(0x303a,16)
      setGsuWord(m,0x301e,0)
      m.expansion.run(3*(2-speed)+5-speed)
      assertEquals(gsuReg(m,1) & 255,1)
      assertEquals(m.read(0x3030) & 64,64)
      assertEquals(gsuReg(m,0) & 255,0)
      m.expansion.run(1)
      assertEquals(gsuReg(m,0) & 255,0x55)
  }

  test("Super FX ROMB preserves a completed host R14 read until the next request") {
    val image = rom()
    image(0x7fd6) = 0x13
    image(8) = 0x55
    image(0x8008) = 0x66
    val m = new Machine(Cartridge.parse(image))
    Seq(0x3f,0xdf,0xef,0).padTo(16,0).zipWithIndex.foreach((v,i) => m.write(0x3100+i,v))
    setGsuWord(m,0x3000,1)
    m.write(0x303a,16)
    m.write(0x301c,8)
    m.expansion.run(5)
    m.write(0x301d,0)
    m.expansion.run(5)
    assertEquals(m.read(0x3030) & 64,64)
    m.expansion.run(1)
    assertEquals(m.read(0x3030) & 64,0)
    setGsuWord(m,0x301e,0)
    m.expansion.run(100)
    assertEquals(m.read(0x3036),1)
    assertEquals(m.read(0x3000),0x55)
  }

  test("Super FX STW commits odd-address bytes separately and LDW waits for both") {
    for speed <- 0 to 1; split <- Seq(false,true) do
      val m = board(0x20,0x13)
      Seq(0x31,0x12,0x41,0).padTo(16,0).zipWithIndex.foreach((v,i) => m.write(0x3100+i,v))
      m.write(0x3000,0x34)
      m.write(0x3001,0x12)
      setGsuWord(m,0x3002,1)
      m.write(0x3039,speed)
      m.write(0x303a,8)
      setGsuWord(m,0x301e,0)
      def run(n: Int): Unit =
        if split then for _ <- 0 until n do m.expansion.run(1)
        else m.expansion.run(n)
      val delay = 6-speed
      run(2*(2-speed)+delay-1)
      assertEquals(m.cart.ram(0x0001) & 255,0)
      run(1)
      assertEquals(m.cart.ram(0x0001) & 255,0x34)
      run(delay-1)
      assertEquals(m.cart.ram(0x0000) & 255,0)
      assertEquals(gsuReg(m,2) & 255,0)
      run(1)
      assertEquals(m.cart.ram(0x0000) & 255,0x12)
      assertEquals(gsuReg(m,2),0x1234)
  }

  test("Super FX buffered STB finishes after STOP and overlaps an independent INC") {
    val m = board(0x20,0x13)
    Seq(0x3d,0x31,0xd2,0).padTo(16,0).zipWithIndex.foreach((v,i) => m.write(0x3100+i,v))
    setGsuWord(m,0x3000,0x56)
    m.write(0x303a,8)
    setGsuWord(m,0x301e,0)
    m.expansion.run(11)
    assert(m.expansion.irq)
    assertEquals(m.read(0x3004),1)
    assertEquals(m.read(0x700000),0)
    m.expansion.run(1)
    assertEquals(m.read(0x700000),0x56)
  }

  test("Super FX consecutive STB writes survive RAM ownership changes without overwriting the port") {
    val m = board(0x20,0x13)
    Seq(0x3d,0x31,0x3d,0x32,0).padTo(16,0).zipWithIndex.foreach((v,i) => m.write(0x3100+i,v))
    setGsuWord(m,0x3000,0x5a)
    setGsuWord(m,0x3004,2)
    m.write(0x303c,1)
    assertEquals(m.read(0x303c),0)
    m.write(0x303a,8)
    setGsuWord(m,0x301e,0)
    m.expansion.run(8)
    m.write(0x303a,0)
    m.expansion.run(80)
    assertEquals(m.cart.ram(0x0000) & 255,0)
    m.write(0x303a,8)
    m.expansion.run(4)
    assertEquals(m.cart.ram(0x0000) & 255,0x5a)
    m.expansion.run(5)
    assertEquals(m.cart.ram(0x0002) & 255,0)
    m.expansion.run(1)
    assertEquals(m.cart.ram(0x0002) & 255,0x5a)
  }

  test("Super FX RPIX drains masked PLOT planes before returning a color at either speed") {
    for speed <- 0 to 1; md <- 0 to 3; split <- Seq(false,true) do
      val m = board(0x20,0x13)
      Seq(0x4e,0x4c,0xa1,0,0x13,0x3d,0x4c,0).padTo(16,0).zipWithIndex.foreach((v,i) => m.write(0x3100+i,v))
      m.write(0x700000,0x55)
      m.write(0x700001,0xff)
      setGsuWord(m,0x3000,0xad)
      m.write(0x3039,speed)
      m.write(0x303a,8+md)
      setGsuWord(m,0x301e,0)
      def run(n: Int): Unit =
        if split then for _ <- 0 until n do m.expansion.run(1)
        else m.expansion.run(n)
      val delay = 6-speed
      val planes = Seq(2,4,4,8)(md)
      run(8*(2-speed)+2*delay-1)
      assertEquals(m.cart.ram(0x0000) & 255,0x55)
      run(1)
      assertEquals(m.cart.ram(0x0000) & 255,0xd5)
      run((3*planes-2)*delay-1)
      assertEquals(m.cart.ram(0x0001) & 255,0x7f)
      assertEquals(gsuReg(m,3) & 255,0)
      run(1)
      assertEquals(gsuReg(m,3) & 255,0xad & ((1 << planes)-1))
  }

  test("Super FX full PLOT row waits for eviction and writes without a masked read") {
    val m = board(0x20,0x13)
    (Seq(0x4e) ++ Seq.fill(9)(0x4c)).padTo(16,0).zipWithIndex.foreach((v,i) => m.write(0x3100+i,v))
    setGsuWord(m,0x3000,3)
    setGsuWord(m,0x301e,0)
    m.expansion.run(100)
    assertEquals(m.cart.ram(0x0000) & 255,0)
    assert(!m.expansion.irq)
    m.write(0x303a,8)
    m.expansion.run(5)
    assertEquals(m.cart.ram(0x0000) & 255,0)
    m.expansion.run(1)
    assertEquals(m.cart.ram(0x0000) & 255,255)
    assertEquals(m.cart.ram(0x0001) & 255,0)
    m.expansion.run(6)
    assertEquals(m.cart.ram(0x0001) & 255,255)
  }

  test("Super FX RPIX flushes two partial 8bpp rows oldest first and preserves COLOR high nibble") {
    val m = board(0x20,0x13)
    Seq(0x4e,0xb4,0x3d,0x4e,0xb5,0x4e,0x4c,0xa1,8,0x4c,0xa1,8,0x3d,0x4c,0,0)
      .zipWithIndex.foreach((v,i) => m.write(0x3100+i,v))
    setGsuWord(m,0x3000,0xab)
    setGsuWord(m,0x3008,4)
    setGsuWord(m,0x300a,0x56)
    m.write(0x303a,11)
    setGsuWord(m,0x301e,0)
    m.expansion.run(30+8*12)
    assertEquals(m.cart.ram(0x0000) & 255,128)
    assertEquals(m.cart.ram(0x0400) & 255,0)
    m.expansion.run(8*12+8*6)
    assertEquals(m.cart.ram(0x0400) & 255,128)
    assertEquals(gsuReg(m,0) & 255,0xa5)
  }

  test("Super FX cached LDW waits for RAM access without requiring ROM") {
    val m = board(0x20,0x13)
    m.write(0x700000,0x34)
    m.write(0x700001,0x12)
    m.write(0x3100,0x41)
    m.write(0x310f,0)
    setGsuWord(m,0x301e,0)
    m.expansion.run(100)
    assertEquals(gsuReg(m,15) & 255,1)
    assertEquals(gsuReg(m,0) & 255,0)
    m.write(0x303a,8)
    m.expansion.run(100)
    assertEquals(gsuReg(m,0),0x1234)
    assert(m.expansion.irq)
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
  test("DSP-1 sine and cosine match all 65536 angles through both command aliases") {
    val d = board(0x20,3).expansion
    val port = 0x208000
    for op <- Seq(4,0x24) do
      var hash = 1
      for angle <- -32768 until 32768 do
        d.writeHost(port,op)
        d.writeHost(port,angle & 255)
        d.writeHost(port,(angle >> 8) & 255)
        d.writeHost(port,0)
        d.writeHost(port,128)
        for _ <- 0 until 2 do
          val word = d.readHost(port,false) | (d.readHost(port,false) << 8)
          hash = hash*31+word
      // Snes9x DSP1 Op04, ascending signed angles, radius -32768.
      assertEquals(hash,738049798)
  }

  test("DSP-1 rotations and all three matrices truncate each Q15 product") {
    val d = board(0x20,3).expansion
    val port = 0x208000
    def send(op: Int,args: Int*): Unit =
      d.writeHost(port,op)
      args.foreach { a =>
        d.writeHost(port,a & 255)
        d.writeHost(port,(a >> 8) & 255)
      }
    def result = (d.readHost(port,false) | (d.readHost(port,false) << 8)).toShort.toInt
    for op <- Seq(0x1c,0x3c) do
      send(op,0,0,0,100,200,-300)
      assertEquals(List.fill(3)(result),List(98,198,-300))
      send(op,16384,16384,16384,100,200,-300)
      assertEquals(List.fill(3)(result),List(300,197,99))
    send(1,16384,16384,0,0)
    send(13,-32768,16384,0)
    assertEquals(List.fill(3)(result),List(-4095,-8190,0))
    send(3,-32768,16384,0)
    assertEquals(List.fill(3)(result),List(4095,8190,0))
    for bank <- 0 to 2 do send(5+16*bank,16384+bank*2,0,0,0)
    for bank <- 0 to 2; op <- Seq(3,9,13,11) do
      send(op+16*bank,-32768,16384,32767)
      assertEquals(result,-8190-bank)
      if op != 11 then
        assertEquals(result,(8190+bank)/2)
        assertEquals(result,8189+bank)
  }

  test("DSP-1 attitude updates preserve axis order, saturation and signed wrap") {
    val dsp = board(0x20,3).expansion
    val port = 0x208000
    def rotate(op: Int,values: Seq[Int]) =
      dsp.writeHost(port,op)
      for v <- values do
        dsp.writeHost(port,v & 255)
        dsp.writeHost(port,(v >>> 8) & 255)
      List.fill(3)((dsp.readHost(port,false) | (dsp.readHost(port,false) << 8)).toShort.toInt)
    for op <- Seq(0x14,0x34) do
      def pitch(x: Int) = rotate(op,List(300,x,7200,120,-63,10))
      assertEquals(pitch(0),List(432,27,7210))
      assertEquals(pitch(16383),List(-32469,16410,-25557))
      assertEquals(pitch(16384),List(-32469,16411,-25557))
      assertEquals(pitch(16385),List(-32467,16412,-25559))
      assertEquals(pitch(-16384),List(-32469,-16357,-25559))
      assertEquals(pitch(-32768),List(167,-32741,7210))
      // Snes9x Op14 reference sweep, signed inputs in Z, X, Y, U, F, L order.
      var hash = 1
      var seed = 41
      for _ <- 0 until 8192 do
        val args = Vector.fill(6) {
          seed = seed*1664525+1013904223
          seed >> 16
        }
        for angle <- rotate(op,args) do hash = hash*31+(angle & 65535)
      assertEquals(hash,-379635095)
  }

  test("DSP-1 projection keeps signed depth and shared coordinate precision") {
    val d = board(0x20,3).expansion
    val port = 0x208000
    def command(op: Int,args: Seq[Int],count: Int) =
      d.writeHost(port,op)
      for v <- args do
        d.writeHost(port,v & 255)
        d.writeHost(port,(v >> 8) & 255)
      List.fill(count)((d.readHost(port,false) | (d.readHost(port,false) << 8)).toShort.toInt)
    command(2,Seq(0,0,256,0,128,0,0),4)
    assertEquals(command(6,Seq(80,-50,0),3),List(39,-25,127))
    assertEquals(command(6,Seq(70,40,300),3),List(-209,-120,-763))
    assertEquals(command(6,Seq(2,2,256),3),List(254,254,32766))
    command(2,Seq(10,-42,700,150,256,7200,4800),4)
    assertEquals(command(6,Seq(1000,900,-500),3),List(294,133,55))
    // Independent Snes9x Op06 reference sweep, including signed coordinate wraps.
    var hash = 1
    for i <- 0 until 512 do
      val values = Vector.tabulate(10)(j => if j == 4 then i+1 else i*1031+j*7307)
      val alias = (i & 3)*16
      command(2+alias,values.take(7),4)
      val got = command(6+alias,values.drop(7),3)
      for v <- got do hash = hash*31+(v & 65535)
    assertEquals(hash,1546180814)
    var seed = 0x1729
    hash = 1
    for _ <- 0 until 4096 do
      val values = Vector.fill(10) {
        seed = seed*1664525+1013904223
        seed >> 16
      }
      command(2,values.take(7),4)
      for v <- command(6,values.drop(7),3) do hash = hash*31+(v & 65535)
    assertEquals(hash,1156986943)
  }

  test("DSP-1 reciprocal and DSP-1B distance match signed coefficient sweeps") {
    val d = board(0x20,3).expansion
    val port = 0x208000
    def put(n: Int): Unit =
      d.writeHost(port,n & 255)
      d.writeHost(port,(n >>> 8) & 255)
    def word = d.readHost(port,false) | (d.readHost(port,false) << 8)
    // Snes9x Op10 and Op28 reference outputs, 16-bit words in port order.
    for op <- Seq(0x10,0x30) do
      var hash = 1
      for n <- -32768 until 32768 do
        d.writeHost(port,op)
        put(n)
        put(n*73)
        hash = 31*hash+word
        hash = 31*hash+word
      assertEquals(hash,2130036334)
    val dsp = d.asInstanceOf[Dsp1]
    assert(!dsp.legacyDistance)
    // Pre-1B odd-bin correction from bsnes DSP1_VERSION < 0x0102.
    for (legacy,expected) <- Seq(false -> -586759842,true -> -938599912,false -> -586759842) do
      dsp.legacyDistance = legacy
      var distance = 1
      for n <- -32768 until 32768 do
        d.writeHost(port,0x28)
        put(n)
        put(n*83)
        put(n*7)
        distance = 31*distance+word
      assertEquals(distance,expected)
  }

  test("DSP-1 camera clipping, raster and targeting share fixed-point screen geometry") {
    val d = board(0x20,3).expansion
    val port = 0x208000
    def command(id: Int,values: Seq[Int],length: Int) =
      d.writeHost(port,id)
      for v <- values do
        d.writeHost(port,v & 255)
        d.writeHost(port,(v >>> 8) & 255)
      List.fill(length)((d.readHost(port,false) | (d.readHost(port,false) << 8)).toShort.toInt)
    def scene(v: Seq[Int],alias: Int) =
      val setup = command(2+alias,v.take(7),4)
      val line = command(10+alias,v.takeRight(1),4)
      d.writeHost(port,128)
      setup ++ line ++ command(14+alias,v.takeRight(2),2)
    assertEquals(scene(List(0,0,300,0,200,3000,16000,70,40),0),
      List(29,-36,474,-1604,994,-1653,294,5587,484,-803))
    // Snes9x Op02, Op0A and Op0E outputs in serial port order.
    var hash = 1
    var seed = 17
    for i <- 0 until 2048 do
      val values = Vector.fill(9) {
        seed = seed*1664525+1013904223
        seed >> 16
      }.updated(4,i%512+1)
      for word <- scene(values,(i & 3)*16) do hash = hash*31+(word & 65535)
    assertEquals(hash,-1659825210)
    def tilted(angle: Int) = scene(List(0,0,300,0,200,3000,angle,70,40),0)
    assertEquals(tilted(14534).takeRight(3),List(5640,484,-804))
    assertEquals(tilted(14535).takeRight(3),List(5642,484,-803))
    assertEquals(tilted(-32768).take(4),List(-35,35,-475,1606))
    command(2,List(10,-42,700,150,256,7200,4800),4)
    assertEquals(command(10,List(32767),8),List(10,-11,8,12,-12,10,-10,-14))
    d.writeHost(port,128)
  }

  test("DSP-1 data dump streams all words through each alias and releases the port") {
    val m = board(0x20,3)
    val port = 0x208000
    val status = 0x20c000
    for op <- List(0x1f,0x17,0x37,0x3f) do
      m.write(port,op)
      m.write(port,0x55)
      assertEquals(m.read(status),0x90)
      m.write(port,0xaa)
      var hash = 0
      for i <- 0 until 2048 do
        assertEquals(m.read(status),if i%2 == 0 then 0x80 else 0x90)
        hash = hash*31+m.read(port)
      assertEquals(m.read(status),0x84)
      assertEquals(hash,-107354664)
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
    assertEquals(word,12) // interpolation truncates below the mathematical length
    send(2,0,0,256,0,128,0,0)
    for _ <- 0 to 3 do word
    send(10,0)
    for _ <- 1 to 2 do assertEquals(List.fill(4)(word),List(515,0,0,515))
    m.write(port,128)
    assertEquals(m.read(0x20c000),0x84)
    assert(!board(0x30,3).cart.supported)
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
  test("SNS-016 sensitivity curves, saturation and retained direction on either port") {
    for port <- 0 to 1 do
      val m = new Machine(Cartridge.parse(rom()))
      val mouse = m.ports(port)
      mouse.kind = DeviceKind.Mouse
      def report(x: Int,y: Int,cycle: Boolean = false): Int =
        mouse.move(x,y)
        m.write(0x4016,1)
        if cycle then m.read(0x4016+port)
        m.write(0x4016,0)
        (0 until 32).foldLeft(0)((v,_) => (v << 1) | (m.read(0x4016+port) & 1))
      assertEquals(report(-64,100),0x013fbf)
      assertEquals(report(0,0),0x010080)
      assertEquals(report(2,-1),0x018102)
      assertEquals(report(0,0),0x018000)
      for (levels,id) <- Seq(Seq(1,2,3,8,10,12,21,21) -> 0x11,Seq(1,4,9,12,20,24,28,28) -> 0x21) do
        for (mag,i) <- levels.zipWithIndex do
          assertEquals(report(i+1,-i-1,i == 0),(id << 16) | 0x8000 | mag*257)
        assertEquals(report(-500,0),(id << 16) | 0x8080 | levels.last)
      mouse.move(5,0)
      assertEquals(report(-5,0,true),0x018080)
      report(-3,-4,true)
      mouse.move(8,8)
      mouse.kind = DeviceKind.Empty
      mouse.kind = DeviceKind.Mouse
      assertEquals(report(0,0),0x010000)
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
    assertEquals(word,0x17bf)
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
  test("Super Scope uses current SETINI height for both cursor reports and beam capture") {
    val m = new Machine(Cartridge.parse(rom()))
    val gun = m.ports(1)
    gun.kind = DeviceKind.Scope
    gun.x = 255
    gun.right = true
    m.write(0x4200,1)
    for y <- Seq(223,224,238,239) do
      gun.y = y
      for height <- Seq(239,224,239) do
        m.write(0x2133,if height == 239 then 4 else 0)
        m.frame(false)
        val visible = y < height
        assertEquals(m.read(0x421b),if visible then 0x40 else 0x42,s"$height lines, y=$y")
        assertEquals(m.read(0x213f) & 64,if visible then 64 else 0)
        m.write(0x4016,1)
        m.write(0x4016,0)
        val buttons = (1 to 8).foldLeft(0)((v,_) => (v << 1) | (m.read(0x4017)&1))
        assertEquals(buttons,if visible then 0x40 else 0x42)
  }
  test("Daisy-chained Justifiers alternate beam latches and report both sets of buttons") {
    val m = new Machine(Cartridge.parse(rom()))
    val gun = m.ports(1)
    gun.kind = DeviceKind.DualJustifier
    gun.x = 230
    gun.y = 60
    gun.left = true
    gun.aimSecond(0x9500,224)
    m.write(0x4200,1)
    def frame(expected: Int): Unit =
      m.frame(false)
      assertEquals(m.read(0x421a),14)
      val data = (1 to 16).foldLeft(0)((v,_) => (v << 1) | (m.read(0x4017) & 1))
      assertEquals(data,expected)
    def counter(addr: Int) = m.read(addr) | ((m.read(addr) & 1) << 8)
    frame(0x55d8)
    assertEquals(counter(0x213c),270)
    assertEquals(counter(0x213d),61)
    assertEquals(m.read(0x213f) & 64,64)
    gun.x = -1
    gun.left = false
    gun.aimSecond(0x4200,224)
    frame(0x5500)
    assertEquals(counter(0x213c),170)
    assertEquals(counter(0x213d),116)
    assertEquals(m.read(0x213f) & 64,64)
    frame(0x5508)
    assertEquals(m.read(0x213f) & 64,0)
    gun.aimSecond(0x8080,224)
    frame(0x5540)
    assertEquals(m.read(0x213f) & 64,0)
    gun.release()
    assertEquals(gun.secondX,-1)
    assert(!gun.secondTrigger)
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
  test("S-DD1 fixed DMA decodes all plane and context modes and clears only its request") {
    // Polynomial hashes of the synthetic stream, independently checked with Snes9x.
    val hashes = Seq(0x3961bc04,0xc1594eff,0xfe41e18a,0xb70c322a,0xbbe78d9c,0x317dbdde,0xace16eb7,0x4f2970c8,
      0xf6112938,0x21957e4c,0x530bb00e,0x586fb726,0x21a21a9e,0xdc270261,0x3dfb342a,0xba42556e)
    for (hash,mode) <- hashes.zipWithIndex do
      val m = board(0x22,0x45)
      for i <- 0 until 4096 do m.cart.rom(0x500+i) = ((i*37+13) ^ (i>>2)).toByte
      m.cart.rom(0x500) = ((mode<<4)|13).toByte
      m.write(0x4800,2)
      m.write(0x4801,3)
      Seq(8,0x80,0,5,0xc0,0,2).zipWithIndex.foreach((v,i) => m.write(0x4310+i,v))
      m.write(0x420b,2)
      assertEquals(m.read(0x4801),1)
      assertEquals(m.read(0xc00500),(mode<<4)|13)
      assertEquals(m.wram.take(512).foldLeft(0)((v,b) => v*31+(b & 255)),hash,s"format $mode")
      m.write(0x306055,123)
      assertEquals(m.read(0x700055),123)
  }
  test("OBC1 selects sprite tables and merges packed attribute bits in SRAM") {
    val m = board(0x20,0x25)
    m.write(0x7ff6,127)
    m.write(0x807ff0,45)
    m.write(0x7ff4,2)
    m.write(0x7ff6,126)
    m.write(0x7ff4,3)
    assertEquals(m.read(0x7dfc),45)
    assertEquals(m.read(0x7e1f),0xb0)
    m.write(0x7ff5,1)
    m.write(0x7ff4,1)
    assertEquals(m.read(0x7a1f),16)
    assertEquals(m.read(0x7ff4),16)
    m.write(0x7ff5,0)
    assertEquals(m.read(0x7ff4),0xb0)
  }
  test("ExHiROM S-RTC latches coherent digits, advances across leap day and persists alongside SRAM") {
    import java.time.{Clock,Instant,ZoneOffset}
    val b = new Array[Byte](0x500000)
    rom(hi=true).copyToArray(b,0x400000)
    b(0x40ffd5) = 0x35
    b(0x40ffd6) = 0x55
    val m = new Machine(Cartridge.parse(b))
    assertEquals(m.cart.mapping,Mapping.ExHiROM)
    def at(s: Long) = Clock.fixed(Instant.ofEpochSecond(s),ZoneOffset.UTC)
    m.cart.rtc.get.clock = at(0)
    val digits = List(9,5,9,5,3,2,8,2,2,4,2,10)
    (List(14,4,13,14,0) ++ digits ++ List(13)).foreach(v => m.write(0x802801,v))
    assertEquals(m.read(0x2800) & 15,15)
    m.cart.rtc.get.clock = at(1)
    assertEquals(List.fill(14)(m.read(0x2800) & 15),digits ++ List(3,15))
    m.write(0x206022,55)
    val dir = Files.createTempDirectory("scsnes-clock")
    try
      m.cart.save(dir)
      val next = new Machine(Cartridge.parse(b))
      next.cart.restore(dir)
      next.cart.rtc.get.clock = at(2)
      assertEquals(next.read(0x206022),55)
      assertEquals(List.fill(15)(next.read(0x802800) & 15),List(15,1,0,0,0,0,0,9,2,2,4,2,10,4,15))
    finally
      for ext <- List(".srm",".rtc") do Files.deleteIfExists(dir.resolve(m.cart.id+ext))
      Files.delete(dir)
  }
  test("unpadded LoROM mirrors its last 1 KiB block and preserves its unpadded save identity") {
    val raw = rom() ++ Array.fill[Byte](1024)(99)
    val cart = Cartridge.parse(raw)
    assertEquals(cart.id,Cartridge.parse(new Array[Byte](512) ++ raw).id)
    assertEquals(cart.rom.length,66560)
    assertEquals(cart.linearRom(66559),99)
    assertEquals(cart.linearRom(131071),99)
    assertEquals(cart.linearRom(131072),0x78)
  }

  test("APUIO reads exclude an SPC response arriving during the last four master clocks") {
    for pal <- Seq(false,true); port <- 0 to 3 do
      val b = rom(pal=pal)
      // LDA samples at 228 and ends at 232. SPC clock 11 lands
      // between them in both regions. The second LDA sees the reply.
      Array(0xa9,0,0xad,0x40+port,0x21,0x85,0,0xad,0x7c+port,0x21,0x85,1,0xdb)
        .map(_.toByte).copyToArray(b)
      val m = new Machine(Cartridge.parse(b))
      m.apu.pc = 0x200
      Array(0,0,0,0x8f,0x47,0xf4+port,0xff).copyToArray(m.apu.ram,0x200)
      m.frame(false)
      assertEquals(m.wram.take(2).map(_&255).toList,List(0,0x47))
  }

  test("65C816 reads a mirrored APUIO port before and after the SPC700 write completes") {
    for pal <- Seq(false,true); port <- 0 to 3 do
      val image = rom(pal=pal)
      Array(0xad,0x7c+port,0x21,0x85,0,0xea,0xea,0xad,0x40+port,0x21,0x85,1,0xdb)
        .map(_.toByte).copyToArray(image)
      val m = new Machine(Cartridge.parse(image))
      m.apu.pc = 0x200
      // Four NOPs then MOV dp,#imm. The first LDA falls inside the
      // store, the second after its final bus cycle (SPC clock 13).
      Array(0,0,0,0,0x8f,0x69,0xf4+port,0xff).copyToArray(m.apu.ram,0x200)
      m.frame(false)
      assertEquals(m.wram.take(2).map(_ & 255).toList,List(0,0x69),s"$pal $port")
  }

  test("Identical 65C816 writes fall on opposite sides of the SPC input midpoint on NTSC and PAL") {
    for pal <- Seq(false,true); port <- 0 to 3; n <- 0 until 6 do
      val image = rom(pal=pal)
      val padding = 2+3*n
      java.util.Arrays.fill(image,0,padding,0xea.toByte)
      Array(0xa9,0x73,0x8d,0x7c+port,0x21,0xdb).map(_.toByte).copyToArray(image,padding)
      val m = new Machine(Cartridge.parse(image))
      m.apu.pc = 0x200
      m.apu.input(port) = 0x19
      // The first read samples at 12.5+2n SPC clocks. The STA ends
      // at master clock 260+42n, just before that on NTSC and after
      // it on PAL. A second read should see the new byte on both.
      Array(0xe4,0xf4+port,0xc4,0xf4,0xe4,0xf4+port,0xc4,0xf5,0xff)
        .copyToArray(m.apu.ram,0x200+5+n)
      m.frame(false)
      assertEquals(m.read(0x2140),if pal then 0x19 else 0x73,s"$pal $port $n")
      assertEquals(m.read(0x2141),0x73)
  }

  test("Multiple host writes in one SPC clock preserve the midpoint and the final pin level") {
    for (ticks,speed) <- Seq(1,2,5,10).zipWithIndex; port <- 0 to 3 do
      val s = new Spc()
      s.pc = 0x200
      Array(0x8f,10 | (speed << 6),0xf0,0xe4,0xf4+port,0xc4,0xf4,
        0xe4,0xf4+port,0xc4,0xf5,0xff).copyToArray(s.ram,0x200)
      s.run(7+(ticks-1)/2)
      s.writeInput(port,0x21,false)
      s.writeInput(port,0x43,true)
      s.run(0)
      s.writeInput(port,0x65,true)
      s.writeInput(port^1,0x17,true)
      s.run(100)
      assertEquals(s.output(0),if (ticks&1) == 1 then 0x21 else 0x65,s"$ticks $port")
      assertEquals(s.output(1),0x65)
  }

  test("Every SPC700 opcode resumes across one-clock slices with the same registers and memory") {
    for op <- 0 to 255; speed <- Seq(0,0x60,0x90) do
      def setup() =
        val s = new Spc()
        s.pc = 0x200
        s.a = 0x43; s.x = 3; s.y = 7; s.s = 0xfd; s.p = 0x41
        Array(0x8f,speed | 10,0xf0,op,0x42,0x03).copyToArray(s.ram,0x200)
        s.ram(0x42) = 0x51
        s.ram(0x342) = 0x33
        s.step()
        s
      def regs(s: Spc) = (s.pc,s.a,s.x,s.y,s.s,s.p,s.dsp.samples)
      val whole = setup()
      val split = setup()
      val clocks = whole.step()
      for _ <- 0 until clocks do split.run(1)
      val label = f"op=$op%02x speed=$speed%02x clocks=$clocks"
      assertEquals(regs(split),regs(whole),label)
      assertEquals(java.util.Arrays.mismatch(split.ram,whole.ram),-1,label)
  }

  test("SPC700 MOVW samples incoming bytes independently without rereading the first port") {
    for port <- 0 to 2; split <- Seq(false,true) do
      val s = new Spc()
      s.pc = 0x200
      Array(0xba,0xf4+port,0xda,0xf4+port,0xff).copyToArray(s.ram,0x200)
      def tick(n: Int): Unit =
        if split then for _ <- 1 to n do s.run(1)
        else s.run(n)
      tick(2)
      s.input(port) = 0x33
      tick(1)
      s.input(port) = 0x77
      tick(1)
      s.input(port+1) = 0x55
      tick(1)
      s.input(port+1) = 0x99
      tick(5)
      assertEquals(s.output.slice(port,port+2).toList,List(0x33,0x55))
  }

  test("A stretched CPUIO read retains the value sampled at the middle of its wait") {
    for (ticks,speed) <- Seq(1,2,5,10).zipWithIndex; port <- 0 to 3 do
      val s = new Spc()
      s.pc = 0x200
      Array(0x8f,10 | (speed << 6),0xf0,0xe4,0xf4+port).copyToArray(s.ram,0x200)
      s.run(7)
      for clock <- 1 to ticks do
        s.input(port) = clock
        s.run(1)
      assertEquals(s.a,(ticks+1)/2)
  }

  test("SPC700 input timing can change a branch while the instruction is in flight") {
    for v <- Seq(0,42) do
      val s = new Spc()
      s.pc = 0x200
      // CBNE $F4,+3 / MOV $F5,#$11 / MOV $F6,#$22 / STOP
      Array(0x2e,0xf4,3,0x8f,0x11,0xf5,0x8f,0x22,0xf6,0xff).copyToArray(s.ram,0x200)
      s.input(0) = v ^ 42
      s.run(2)
      s.input(0) = v
      s.run(30)
      assertEquals(s.output(1),if v == 0 then 0x11 else 0)
      assertEquals(s.output(2),0x22)
  }

  test("SPC700 MOVW publishes each port byte at its own write cycle across host slices") {
    val ticks = Array(1,2,5,10)
    for internal <- 0 to 3; external <- 0 to 3; port <- 0 to 2 do
      val spc = new Spc()
      spc.pc = 0x200
      spc.a = 0x35
      spc.y = 0x79
      Array(0x8f,10 | (internal << 6) | (external << 4),0xf0,0xda,0xf4+port,0xff)
        .copyToArray(spc.ram,0x200)
      // MOV TEST,#imm takes five clocks. MOVW fetches two bytes in
      // RAM, reads the first port, then writes A and Y in order.
      val low = 5+2*ticks(external)+2*ticks(internal)
      val high = low+ticks(internal)
      for clock <- 1 to high do
        spc.run(1)
        assertEquals(spc.output(port),if clock >= low then 0x35 else 0,s"$internal $external $port $clock")
        assertEquals(spc.output(port+1),if clock >= high then 0x79 else 0)
  }

  test("SPC700 CONTROL clears host data received before the write but not after it") {
    for mask <- Seq(16,32,48) do
      val spc = new Spc()
      spc.pc = 0x200
      Array(0x8f,mask,0xf1,0xff).copyToArray(spc.ram,0x200)
      java.util.Arrays.fill(spc.input,1)
      spc.run(4)
      assertEquals(spc.input.toList,List.fill(4)(1))
      java.util.Arrays.fill(spc.input,2)
      spc.run(1)
      for i <- 0 to 3 do assertEquals(spc.input(i),if (mask & (16 << (i/2))) != 0 then 0 else 2)
      java.util.Arrays.fill(spc.input,3)
      spc.run(20)
      assertEquals(spc.input.toList,List.fill(4)(3))
  }

  test("SPC700 SLEEP and STOP never emit a DSP sample ahead of the host clock") {
    for op <- Seq(0xef,0xff); internal <- 0 to 3; external <- 0 to 3 do
      val spc = new Spc()
      spc.pc = 0x200
      Array(0x8f,10 | (internal << 6) | (external << 4),0xf0,op,0x8f,42,0xf4)
        .copyToArray(spc.ram,0x200)
      // MOV TEST,#imm and the halt opcode have finished by clock 35.
      spc.run(40)
      for t <- 41 to 256 do
        spc.run(1)
        assertEquals(spc.dsp.samples,t/32,s"op=$op i=$internal e=$external clock=$t")
      assertEquals(spc.pc,0x204)
      assertEquals(spc.output(0),0)
  }

  test("SPC700 halted timers retain their clock ratios across fragmented host slices") {
    val duration = Array(1,2,5,10)
    for op <- Seq(0xef,0xff); internal <- 0 to 3; external <- 0 to 3; split <- Seq(false,true) do
      val spc = new Spc()
      spc.pc = 0x200
      Array(0x8f,1,0xfc,0x8f,4,0xf1,0x8f,10 | (internal << 6) | (external << 4),0xf0,op)
        .copyToArray(spc.ram,0x200)
      // Three MOVs, opcode fetch, then 37 pairs of PC read and idle.
      val clocks = 15 + 38*duration(external) + 37*duration(internal)
      val timerTicks = 15 + (38 << external) + (37 << internal)
      if split then for _ <- 0 until clocks do spc.run(1)
      else spc.run(clocks)
      assertEquals(spc.dsp.samples,clocks/32)
      // The SGB driver handoff disables counting but leaves T2OUT readable.
      spc.startSgbDriver(0x300)
      Array(0xe4,0xff,0xc4,0xf4,0xff).copyToArray(spc.ram,0x300)
      spc.run(10)
      assertEquals(spc.output(0),(timerTicks/16)&15,s"$op $internal $external split=$split")
  }

  test("SPC700 IPL rechecks a transient command without accepting stale port data") {
    val s = new Spc()
    def until(done: => Boolean): Unit =
      var left = 2048
      while left > 0 && !done do
        s.step()
        left -= 1
      assert(done)
    until(s.output(1) == 0xbb)
    s.input(2) = 0x80
    s.input(3) = 2
    s.input(1) = 1
    s.input(0) = 0xcc
    until(s.output(0) == 0xcc)
    s.input(1) = 0x31
    s.input(0) = 0
    until(s.ram(0x280) == 0x31 && s.y == 1)
    s.input(1) = 0x72
    s.input(0) = 2
    until((s.p & 128) != 0) // first CMP observed the skipped count
    s.input(0) = 0
    for _ <- 1 to 24 do s.step()
    assertEquals(s.output(0),0)
    assertEquals(s.ram(0x281),0)
    assertEquals(s.y,1)
    s.input(1) = 0x45
    s.input(0) = 1
    until(s.ram(0x281) == 0x45)
    s.input(1) = 0
    s.input(0) = 3
    until(s.pc == 0x280)
    assertEquals((s.a,s.x,s.y,s.s),(0,0,0,0xef))
  }

  test("SPC700 IPL transfers across counter wraps and chains a second block above $8000") {
    val s = new Spc()
    def waitFor(done: => Boolean): Unit =
      var remaining = 2048
      while !done && remaining > 0 do
        s.step()
        remaining -= 1
      assert(done)
    def command(token: Int,address: Int,mode: Int): Unit =
      s.input(2) = address & 255
      s.input(3) = address >> 8
      s.input(1) = mode
      s.input(0) = token
      waitFor(s.output(0) == token)
    waitFor(s.output(1) == 0xbb)
    var token = 0xcc
    for (start,length) <- Seq((0x7f80,512),(0x9203,259)) do
      command(token,start,1)
      for i <- 0 until length do
        s.input(1) = (i*37+i/256+7) & 255
        s.input(0) = i & 255
        waitFor(s.output(0) == (i & 255))
      token = (length+1) & 255
    command(token,0x9203,0)
    waitFor(s.pc == 0x9203)
    for (start,length) <- Seq((0x7f80,512),(0x9203,259)); i <- 0 until length do
      assertEquals(s.ram(start+i),(i*37+i/256+7) & 255)
    assertEquals((s.ram(0),s.ram(1)),(3,0x92))
  }

  test("an optional 64-byte SPC700 IPL supplies reset code and rejects invalid lengths") {
    val dir = Files.createTempDirectory("scsnes-ipl")
    val image = dir.resolve("test.sfc")
    val ipl = dir.resolve("ipl.rom")
    try
      Files.write(image,rom())
      val code = new Array[Byte](64)
      code(0) = 0xff.toByte // STOP if reset wrongly starts at $FFC0
      Array(0x8f,0x5a,0xf4,0xff).map(_.toByte).copyToArray(code,16)
      code(62) = 0xd0.toByte
      code(63) = 0xff.toByte
      Files.write(ipl,code)
      val m = new Machine(Cartridge.load(image,dir))
      m.frame(false)
      assertEquals(m.read(0x2140),90)
      Files.write(ipl,code.take(63))
      intercept[IllegalArgumentException](Cartridge.load(image,dir))
    finally
      Files.deleteIfExists(image)
      Files.deleteIfExists(ipl)
      Files.delete(dir)
  }

  test("SPC700 reset vector selects ARAM and IPL overlay hides writes until disabled") {
    val code = new Array[Int](64)
    code(0) = 0x42
    code(62) = 0x34
    code(63) = 0x12
    val spc = new Spc(code)
    assertEquals(spc.pc,0x1234)
    Array(0xe8,0x65,0xc5,0xc0,0xff, // write under the overlay
          0xe5,0xc0,0xff,0xc4,0xf4, // read ROM
          0x8f,0,0xf1,0xe5,0xc0,0xff,0xc4,0xf5, // read RAM
          0x8f,128,0xf1,0xe5,0xc0,0xff,0xc4,0xf6,0xff).copyToArray(spc.ram,0x1234)
    spc.run(128)
    assertEquals(spc.output.take(3).toList,List(0x42,0x65,0x42))
    assertEquals(spc.ram(0xffc0),0x65)
  }

  test("APUIO accesses beyond the field boundary use next-field time without moving its PCM") {
    for pal <- Seq(false,true); write <- Seq(false,true) do
      val lines = if pal then 312 else 262
      val image = rom(pal=pal)
      // 186 reset clocks, 40 refresh clocks per line. End the absolute
      // access 24 clocks past the boundary, starting 6 clocks before it.
      val delay = 1324*lines+24-186-30
      val pairs = (delay%14)/2
      val nops = delay/14-pairs
      java.util.Arrays.fill(image,0,nops,0xea.toByte)
      val code = Array.fill(pairs)(Array(0xa9,0x71)).flatten ++
        Array(if write then 0x8d else 0xad,0x40,0x21,0x85,0,0xdb)
      code.map(_.toByte).copyToArray(image,nops)
      val m = new Machine(Cartridge.parse(image))
      m.cpu.a = 0x71
      val spc = m.apu
      val quota = (1364L*lines*1024000/m.clock).toInt
      spc.pc = 0x200
      spc.input(0) = 0x39
      // The port read samples half a clock into the next field, or
      // the port write completes one full clock into it.
      val lead = quota+1-(if write then 3 else 5)
      if (lead&1) != 0 then spc.ram(0x200) = 0xe4 // three clocks instead of a NOP
      val start = 0x200+lead/2+(lead&1)
      val program = if write then Array(0xe4,0xf4,0xc4,0xf5,0xff) else Array(0x8f,0x53,0xf4,0xff)
      program.copyToArray(spc.ram,start)
      // Put a sample boundary at the first clock of the next field.
      val phase = 31-(quota&31)
      // A changing stereo noise voice exposes duplicated or missing
      // samples even when the field totals happen to be correct.
      val reference = new Dsp(new Array[Int](65536))
      for d <- Seq(reference,spc.dsp) do
        d.write(0x6c,0x3f)
        d.write(0x3d,1)
        d.write(0,127)
        d.write(1,64)
        d.write(0x0c,127)
        d.write(0x1c,127)
        d.write(7,127)
        d.write(0x4c,1)
      spc.dsp.advance(phase)
      reference.advance(phase+quota)
      m.frame(false)
      val first = spc.dsp.samples
      assertEquals(first,(quota+phase)/32)
      assertEquals(java.util.Arrays.mismatch(spc.dsp.pcm,0,first*4,reference.pcm,0,first*4),-1)
      m.frame(false)
      val clocks = 2728L*lines-(if pal then 0 else 4)
      assertEquals(first+spc.dsp.samples,((clocks*1024000/m.clock+phase)/32).toInt)
      reference.samples = 0
      reference.advance((clocks*1024000/m.clock).toInt-quota)
      val bytes = reference.samples*4
      assert(reference.pcm.take(4).exists(_ != 0))
      assertEquals(java.util.Arrays.mismatch(spc.dsp.pcm,0,bytes,reference.pcm,0,bytes),-1)
      if write then assertEquals(spc.output(1),0x39,s"PAL=$pal")
      else assertEquals(m.wram(0)&255,0x53,s"PAL=$pal")
  }

  test("two 64 KiB DMA transfers into the APU cannot overrun a field of audio") {
    val bytes = rom()
    Array(0xa9,3,0x8d,0x0b,0x42,0xdb).map(_.toByte).copyToArray(bytes)
    val m = new Machine(Cartridge.parse(bytes))
    for ch <- 0 to 1 do
      Seq(0,0x40+ch,0,0,0x7e+ch,0,0).zipWithIndex.foreach((v,i) => m.write(0x4300+ch*16+i,v))
      m.wram((ch << 16)+65535) = (0x31+ch).toByte
    var total = 0
    for _ <- 1 to 4 do
      m.frame(false)
      val n = m.apu.dsp.samples
      assert(n >= 531 && n <= 534,s"$n samples")
      total += n
    assert(m.cpu.stopped)
    assertEquals(m.apu.input.take(2).toList,List(0x31,0x32))
    assert(math.abs(total-2130) <= 1)
  }

  test("SPC700 port latches survive changes to underlying ARAM by the DSP") {
    val code = new Array[Int](64)
    Array(0x8f,0x55,0xf2,0x8f,0x12,0xf8,0x8f,0x34,0xf9,
      0xfa,0xf2,0xf4,0xfa,0xf8,0xf5,0xfa,0xf9,0xf6,0xff).copyToArray(code)
    code(62) = 0xc0
    code(63) = 0xff
    val spc = new Spc(code)
    for _ <- 1 to 3 do spc.step()
    assertEquals(spc.ram(0xf2),0x55)
    java.util.Arrays.fill(spc.ram,0xf0,0x100,0)
    for _ <- 1 to 3 do spc.step()
    assertEquals(spc.output.take(3).toList,List(0x55,0x12,0x34))
  }

  test("S-DSP latches delay at offset zero and base for the following stereo pair") {
    val ram = Array.fill(65536)(0x55)
    val d = new Dsp(ram)
    d.write(0x6c,0)
    d.write(0x6d,0x20)
    d.write(0x7d,1)
    d.sample()
    assertEquals(ram(0),0)
    assertEquals(ram(0x2000),0x55)
    d.write(0x7d,0)
    d.write(0x6d,0x30)
    d.sample()
    d.sample()
    assertEquals(ram(0x2004),0)
    assertEquals(ram(0x3008),0)
    for _ <- 3 until 512 do d.sample()
    assertEquals(ram(0x37ff),0)
    assertEquals(ram(0x3000),0x55)
    d.sample()
    assertEquals(ram(0x3000),0)
    ram(0x3000) = 0x55
    d.sample()
    assertEquals(ram(0x3000),0)
  }

  test("S-DSP key-on delays ENVX, then direct gain gives way to key-off release") {
    val d = new Dsp(new Array[Int](65536))
    d.write(0x6c,0x20)
    d.write(7,0x60)
    d.write(0x4c,1)
    for _ <- 1 to 7 do
      d.sample()
      assertEquals(d.reg(8),0)
    // V9 publishes ENVX on cycle 4, after the preceding sample's V3.
    d.advance(4)
    assertEquals(d.reg(8),0)
    d.advance(1)
    assertEquals(d.reg(8),96)
    d.advance(27)
    d.write(0x5c,1)
    for _ <- 1 to 4 do d.sample()
    assertEquals(d.reg(8),95)
  }

  test("S-DSP KON and the ADSR rate divider keep the same phase at both key slots") {
    // Rate 28 ticks every fourth sample. With maximum sustain and no
    // sustain decay, the first decay proposal must miss the tick in both
    // possible alignments of the two-sample KON latch.
    for offset <- Seq(0,2) do
      val ram = new Array[Int](65536)
      ram(0x201) = 1
      ram(0x100) = 0xc3
      ram(0x101) = 0x77
      ram(0x102) = 0x77
      val d = new Dsp(ram)
      d.write(0x6c,0)
      d.write(0x6d,0x40)
      d.write(0x5d,2)
      d.write(0x4d,1)
      d.write(0,127)
      d.write(5,0xef)
      d.write(6,0xe0)
      d.advance(32*offset)
      d.write(0x4c,1)
      d.advance(32*9)
      def echo = ram(0x4000) | (ram(0x4001) << 8)
      val peak = echo
      assert(peak > 0)
      d.sample()
      assertEquals(echo,peak)
  }

  test("BRR at pitch zero holds the first four-sample window and follows gain changes") {
    val ram = new Array[Int](65536)
    ram(0x201) = 1 // keep the directory outside the initial echo buffer at $0000
    ram(0x100) = 0xc3
    ram(0x101) = 0x54
    ram(0x102) = 0x30
    val d = new Dsp(ram)
    d.write(0x6c,0)
    d.write(0x6d,0x40)
    d.write(0x5d,2)
    d.write(0x4d,1)
    d.write(0,32)
    d.write(7,64)
    d.write(0x4c,1)
    for _ <- 1 to 12 do d.sample()
    def echo = ram(0x4000) | (ram(0x4001) << 8)
    val held = echo
    assert(held > 0)
    d.sample()
    assertEquals(echo,held)
    d.write(7,32)
    d.sample()
    d.sample()
    assertEquals(echo,held)
    d.sample()
    assert(math.abs(echo*2-held) <= 4)
  }

  test("S-DSP four-tap interpolation matches measured coefficients and intermediate overflow") {
    assertEquals((0 until 512).foldLeft(0)((h,i) => h*31+Gaussian.coefficient(i)),-614150672)
    assertEquals(Gaussian(0,0,16384,0,0),10440)
    assertEquals(Gaussian(0,-32768,-32768,-32768,0),32752)
    assertEquals(Gaussian(255,0,-32768,-32768,-32768),-32768)
  }
  test("S-DSP echo wraps the first seven taps, saturates the last and keeps stereo separate") {
    val ram = new Array[Int](65536)
    val dsp = new Dsp(ram)
    dsp.write(0x6c,32)
    dsp.write(0x2c,64)
    dsp.write(0x3c,64)
    ram(1) = 0x40
    for i <- 0 until 8 do dsp.write(i*16+15,64)
    for i <- 0 until 8 do dsp.sample()
    def left(i: Int) = ((dsp.pcm(4*i) & 255) | (dsp.pcm(4*i+1) << 8))
    assertEquals(left(3),16383)
    assertEquals(left(4),-12288)
    assertEquals(left(7),0)
    assertEquals(dsp.pcm(15),0.toByte)
  }
  test("Skipped interlaced fields still supply the opposite rows for every background mode") {
    for mode <- 0 until 8; pal <- Seq(false,true) do
      val m = new Machine(Cartridge.parse(rom(pal=pal)))
      val p = m.ppu
      m.write(0x2100,15)
      m.write(0x2105,mode)
      m.write(0x2133,if pal then 5 else 1)
      p.palette(0) = 31
      m.frame()
      p.palette(0) = 31 << 5
      m.frame(false)
      p.palette(0) = 31 << 10
      m.frame()
      assertEquals((p.width,p.rows),(512,if pal then 478 else 448))
      for row <- 0 until p.rows do
        val expected = if row%2 == 0 then 0xff0000ff else 0xff00ff00
        assertEquals(p.pixels(512*row+511),expected,s"mode=$mode pal=$pal row=$row")
  }

  test("An in-field SETINI write moves the NMI handler to the new vblank line") {
    for pal <- Seq(false,true); initial <- Seq(0,4) do
      val image = rom(pal=pal)
      def emit(offset: Int,bytes: Int*): Unit =
        bytes.zipWithIndex.foreach((value,i) => image(offset+i) = value.toByte)
      // Enable NMI, change overscan, then wait. Handler latches the
      // vertical beam position and saves both bytes in direct page RAM.
      emit(0,0xa9,0x80,0x8d,0,0x42,0xa9,initial^4,0x8d,0x33,0x21,0xcb,0x80,0xfd)
      emit(0x100,0xad,0x37,0x21,0xad,0x3d,0x21,0x85,0,0xad,0x3d,0x21,0x85,1,0xdb)
      emit(0x7ffa,0,0x81)
      val m = new Machine(Cartridge.parse(image))
      m.write(0x2133,initial)
      m.frame(false)
      assert(m.cpu.stopped)
      assertEquals((m.wram(0)&255) | ((m.wram(1)&1)<<8),if initial == 0 then 240 else 225)
  }

  test("Extending the picture inside the NMI handler generates a second edge at line 240") {
    for pal <- Seq(false,true) do
      val image = rom(pal=pal)
      // Clear X, enable NMI and wait. Each interrupt records the beam
      // position, acknowledges RDNMI and requests the 239-line picture.
      val main = Array(0xa2,0,0xa9,0x80,0x8d,0,0x42,0xcb,0x80,0xfd)
      val handler = Array(0xad,0x37,0x21,0xad,0x3d,0x21,0x95,0,0xe8,
        0xad,0x3d,0x21,0xad,0x10,0x42,0xa9,4,0x8d,0x33,0x21,0x40)
      main.map(_.toByte).copyToArray(image)
      handler.map(_.toByte).copyToArray(image,0x100)
      image(0x7ffa) = 0
      image(0x7ffb) = 0x81.toByte
      val m = new Machine(Cartridge.parse(image))
      m.frame(false)
      assertEquals(m.cpu.x,2)
      assertEquals(m.wram.take(2).map(_ & 255).toList,List(225,240))
  }

  test("NTSC short line and interlaced NTSC/PAL field timing independent of background mode") {
    for pal <- Seq(false,true); interlace <- Seq(false,true) do
      val m = new Machine(Cartridge.parse(rom(pal=pal)))
      if interlace then m.write(0x2133,1)
      def nanos(clocks: Int) = clocks*1000000000L/m.clock
      val nominal = m.lines*1364
      m.frame(false)
      assert(!m.ppu.oddField)
      assertEquals(m.frameNanos,nanos(nominal + (if interlace then 1364 else 0)))
      m.frame(false)
      assert(m.ppu.oddField)
      assertEquals(m.frameNanos,nanos(nominal + (if pal && interlace then 4 else if !pal && !interlace then -4 else 0)))
  }
  test("DSP-2 tile conversion, overlay, reversal, unsigned product and downsampling") {
    val m = board(0x20,5)
    def send(data: Int*): Unit = data.foreach(v => m.write(0x206000,v))
    def read(n: Int) = List.fill(n)(m.read(0xa08000))
    send(1)
    for _ <- 0 until 8 do send(0x01,0x23,0x45,0x6f)
    assertEquals(read(32),List.fill(8)(List(0x55,0x33)).flatten ++ List.fill(8)(List(15,1)).flatten)
    send(3,15,5,2,0x12,0x34,0xf5,0x6f)
    assertEquals(read(2),List(0x15,0x64))
    send(6,0,6,2,0x12,0x34)
    assertEquals(read(2),List(0x43,0x21))
    send(9,255,255,255,255)
    assertEquals(read(4),List(1,0,254,255))
    send(13,8,2,0x01,0x23,0x45,0x67)
    assertEquals(read(2),List(0x02,0x46))
  }
  test("S-DD1 page selection changes the DMA source, incrementing reads stay raw") {
    val b = rom().padTo(0x200000,0.toByte)
    b(0x7fd5) = 0x22
    b(0x7fd6) = 0x43
    b(0x100011) = 42
    b(0x100012) = 97
    val m = new Machine(Cartridge.parse(b))
    m.write(0x804804,1)
    assertEquals(m.read(0xc00011),42)
    m.write(0x4800,1)
    m.write(0x4801,1)
    Seq(0,0x80,17,0,0xc0,2,0).zipWithIndex.foreach((v,i) => m.write(0x4300+i,v))
    m.write(0x420b,1)
    assertEquals(m.wram.take(2).toList,List[Byte](42,97))
    m.write(0x4804,0)
    assertEquals(m.read(0xc00011),0)
  }
  test("Eight SDL virtual pads remain independent through two multitaps") {
    val sdl = com.sun.jna.Native.load(java.nio.file.Path.of("native/SDL2.dll").toAbsolutePath.toString,classOf[VirtualSdl])
    val pref = Preferences.userRoot().node("sc-snes-tests/"+java.util.UUID.randomUUID())
    val usb = new Pads(sdl,pref,i => sdl.SDL_JoystickIsVirtual(i) != 0)
    val devices = Vector.fill(8)(sdl.SDL_JoystickAttachVirtual(0,2,12,1))
    try
      assert(devices.forall(_ >= 0))
      usb.poll()
      val m = new Machine(Cartridge.parse(rom()))
      for p <- m.ports do p.kind = DeviceKind.Multitap
      for i <- 0 until 8 do
        val joy = usb.device(i).get.joy
        assertEquals(sdl.SDL_JoystickSetVirtualButton(joy,List(1,0,8,9,2,3,4,5)(i),1),0)
      usb.poll()
      for i <- 0 until 8 do m.pads(i) = usb.device(i).get.mask
      m.write(0x4016,1); m.write(0x4016,0)
      def pair(reg: Int) = (0 until 16).foldLeft((0,0)) { case ((a,b),_) =>
        val bits = m.read(reg)
        (2*a+(bits & 1),2*b+((bits >> 1) & 1))
      }
      assertEquals(pair(0x4016),(0x8000,0x40))
      assertEquals(pair(0x4017),(0x4000,0x2000))
      m.write(0x4201,0)
      assertEquals(pair(0x4016),(0x20,0x10))
      assertEquals(pair(0x4017),(0x1000,0x80))
    finally
      devices.reverse.filter(_ >= 0).foreach(i => sdl.SDL_JoystickDetachVirtual(i))
      usb.close()
      pref.removeNode()
  }
  test("DRAM refresh advances the 5A22 multiplier and divider by five steps") {
    for divide <- Seq(false,true); padding <- 19 to 23 do
      val b = rom()
      java.util.Arrays.fill(b,0,padding,0xea.toByte)
      // At 20 NOPs, STA completes at H=512 and LDA samples the
      // arithmetic unit on its fourth cycle, starting at H=536.
      Array(0xa9,1,0x8d,if divide then 6 else 3,0x42,
        0xad,if divide then 0x17 else 0x16,0x42,0x85,0,0xdb).map(_.toByte).copyToArray(b,padding)
      val m = new Machine(Cartridge.parse(b))
      m.write(0x4202,0xff)
      m.frame(false)
      val steps = if padding >= 20 && padding <= 22 then 8 else 3
      val expected = if divide then 0xffff >>> (8+steps) else (1 << steps)-1
      assertEquals(m.wram(0)&255,expected,s"divide=$divide padding=$padding")
  }

  test("A DMA spanning refresh advances division only for the five refresh slots") {
    for length <- Seq(4,64,96) do
      val b = rom()
      // Divide FFFF by 1, start DMA, then read the partial remainder.
      Array(0xa9,1,0x8d,6,0x42,0x8d,11,0x42,0xad,0x16,0x42,0x85,0,0xdb)
        .map(_.toByte).copyToArray(b)
      val m = new Machine(Cartridge.parse(b))
      Seq(0,0x32,0,1,0x7e,length,0).zipWithIndex.foreach((v,i) => m.write(0x4300+i,v))
      m.frame(false)
      // Four STA cycles and three LDA cycles (including the prefetch).
      val steps = if length == 4 then 7 else 12
      assertEquals(m.wram(0)&255,(0xffff >>> steps)&255,s"length=$length")
  }

  test("Busy WRMPYB and WRDIVB writes replace the accumulator but do not restart the active shift") {
    for divide <- Seq(false,true); trigger <- Seq(0x4203,0x4206) do
      val m = new Machine(Cartridge.parse(rom()))
      m.write(0x4202,0xff)
      m.write(0x4204,0x34)
      m.write(0x4205,0x12)
      m.write(if divide then 0x4206 else 0x4203,3)
      for _ <- 1 to 3 do m.read(0x808000)
      m.write(trigger,7)
      val seed = if trigger == 0x4203 then 0 else 0x1234
      assertEquals(m.read(0x4216),seed & 255)
      for _ <- 1 to (if divide then 11 else 3) do m.read(0x808000)
      def result(addr: Int) = m.read(addr) | (m.read(addr+1) << 8)
      assertEquals(result(0x4216),if divide then seed%3 else seed+240*3)
      assertEquals(result(0x4214),if divide then seed/3 else 3)
  }

  test("DMA registers power up high, mirror B at F and leave C through E on open bus") {
    val m = new Machine(Cartridge.parse(rom()))
    for n <- 0 until 8 do
      val base = 0x4300+n*16
      for reg <- (0 to 11) :+ 15 do assertEquals(m.read(base+reg),255,s"channel=$n reg=$reg")
      m.write(base+11,0x10+n)
      assertEquals(m.read(0x800000+base+15),0x10+n)
      m.write(0x3f0000+base+15,0x20+n)
      for reg <- 12 to 14 do
        m.write(base+reg,0xaa)
        m.write(0x7e0000,reg+n)
        assertEquals(m.read(0xbf0000+base+reg),reg+n)
    for n <- 0 until 8 do assertEquals(m.read(0x430b+n*16),0x20+n)
  }

  test("65C816 DMA register holes return the last operand byte on absolute and long reads") {
    val image = rom()
    Array(0xa9,0x59,0x8d,0x4f,0x43,0xad,0x4b,0x43,0x85,0,
      0xad,0x4c,0x43,0x85,1,0xaf,0x4e,0x43,0x81,0x85,2,0xdb)
      .map(_.toByte).copyToArray(image)
    val m = new Machine(Cartridge.parse(image))
    m.frame(false)
    assertEquals(m.wram.take(3).map(_ & 255).toList,List(0x59,0x43,0x81))
  }

  test("5A22 partial products, quotient latency and divide-by-zero on slow and fast buses") {
    val m = new Machine(Cartridge.parse(rom()))
    def word(reg: Int) = m.read(reg) | (m.read(reg+1) << 8)
    for speed <- Seq(0,1) do
      m.write(0x420d,speed)
      m.write(0x4202,0x81)
      m.write(0x4203,3)
      assertEquals(m.read(0x4216),0)
      assertEquals(m.read(0x4216),3)
      for _ <- 0 until 5 do m.read(0x808000)
      assertEquals(m.read(0x4216),3)
      assertEquals(word(0x4216),387)
      assertEquals(word(0x4214),3)
      m.write(0x4204,0x34)
      m.write(0x4205,0x12)
      m.write(0x4206,7)
      for _ <- 0 until 15 do m.read(0x808000)
      assertEquals(m.read(0x4216),0x1234%14)
      assertEquals(word(0x4214),0x1234/7)
      assertEquals(word(0x4216),0x1234%7)
      m.write(0x4206,0)
      for _ <- 0 until 16 do m.read(0x808000)
      assertEquals(word(0x4214),65535)
      assertEquals(word(0x4216),0x1234)
  }
  test("DMA cannot use WRAM and its sequential data port together, including mirrors") {
    for bank <- Seq(0,0x80,0x7e,0x7f); direction <- Seq(0,128) do
      val m = new Machine(Cartridge.parse(rom()))
      val source = (bank << 16) | 0x1700
      m.write(source,66)
      m.write(0,44)
      Seq(direction,0x80,0,0x17,bank,1,0).zipWithIndex.foreach((v,i) => m.write(0x4300+i,v))
      m.write(0x420b,1)
      assertEquals(m.read(0x2180),44)
      assertEquals(m.read(source),if direction == 0 then 66 else 0)
      assertEquals(m.read(0x4302),1)
  }
  test("Blocked DMA A-bus ports still clock WMDATA exactly once in either direction") {
    val m = new Machine(Cartridge.parse(rom()))
    val ports = Seq(0x2100,0x2180,0x21ff,0x4000,0x4016,0x41ff,0x4200,0x4201,0x421f,0x4300,0x431b,0x437f)
    for bank <- Seq(0,0x3f,0x80,0xbf); addr <- ports; direction <- Seq(0,128) do
      m.write(0x2181,0)
      m.write(0x2182,1)
      m.write(0x2183,0)
      m.wram(0x100) = 0x55
      m.wram(0x101) = 0x66
      m.write(0x431b,0x11)
      m.pads(0) = 0x8000
      m.write(0x4016,1)
      m.write(0x4016,0)
      Seq(direction,0x80,addr&255,addr>>8,bank,1,0).zipWithIndex.foreach((v,i) => m.write(0x4300+i,v))
      m.write(0x420b,1)
      val label = f"bank=$bank%02x addr=$addr%04x direction=$direction"
      assertEquals(m.wram(0x100)&255,if direction == 0 then 0 else 0x55,label)
      assertEquals(m.read(0x2180),0x66,label)
      assertEquals(m.read(0x4016)&1,1,label)
      assertEquals(m.read(0x4213),255,label)
      assertEquals(m.read(0x431b),0x11,label)
      assertEquals(m.ppu.r(0),128,label)
      assertEquals(m.read(0x4302) | (m.read(0x4303)<<8),addr+1,label)
  }

  test("HDMA table reads cannot consume WRAM or controller ports in mirrored I/O banks") {
    for bank <- Seq(0,0x3f,0x80,0xbf); address <- Seq(0x2180,0x4016,0x4201,0x4300); mode <- Seq(1,65) do
      val m = new Machine(Cartridge.parse(rom()))
      m.write(0x2182,1)
      m.wram(0x100) = 1
      m.pads(0) = 0x8000
      m.write(0x4016,1)
      m.write(0x4016,0)
      Seq(mode,0x32,address&255,address>>8,bank,0xff,0xff,0x7e).zipWithIndex.foreach {
        (v,i) => m.write(0x4300+i,v)
      }
      m.write(0x420c,1)
      m.frame(false)
      assertEquals(m.read(0x2180),1)
      assertEquals(m.read(0x4016)&1,1)
      assertEquals(m.read(0x4308) | (m.read(0x4309)<<8),address+(if mode == 1 then 1 else 2))
      if mode == 65 then assertEquals(m.read(0x4305) | (m.read(0x4306)<<8),0)
  }

  test("HDMA fetches the table on a held line without incrementing its pointer") {
    val m = board(0x20,3)
    val port = 0x208000
    Seq(0x1f,0,0).foreach(m.write(port,_))
    for _ <- 0 until 70 do m.read(port)
    // The streaming data port now returns 2,0,4,0,8. Consume count and
    // data, discard 4, consume terminator, then leave 8 for the CPU.
    Seq(0,0x32,0,0x80,0x20).zipWithIndex.foreach((v,i) => m.write(0x4300+i,v))
    m.write(0x420c,1)
    m.frame(false)
    assertEquals(m.read(0x4308),3)
    assertEquals(m.read(port),8)
  }

  test("HDMA cancels the overlapping general DMA channel but lets the next channel finish") {
    val code = rom()
    Array(0xa9,3,0x8d,0x0b,0x42,0xe6,1,0xdb).map(_.toByte).copyToArray(code)
    val m = new Machine(Cartridge.parse(code))
    Seq(1,0x3f,0).zipWithIndex.foreach((v,i) => m.write(0x200+i,v))
    for n <- 0 to 1 do
      Seq(0,0x32,0,2+n,0x7e,0,1).zipWithIndex.foreach((v,i) => m.write(0x4300+16*n+i,v))
    m.write(0x420c,1)
    m.frame(false)
    def word(i: Int) = m.read(i) | (m.read(i+1)<<8)
    val sent = word(0x4302)-0x200
    assert(sent > 0 && sent < 256)
    assertEquals(word(0x4305),256-sent)
    assertEquals(word(0x4308),0x203)
    assertEquals(word(0x4312),0x400)
    assertEquals(word(0x4315),0)
    assertEquals(m.read(1),1)
  }

  test("Late HDMA channels inherit the shared setup transfer flag but keep their own pointers") {
    for channel <- 0 until 8; setup <- Seq(false,true); indirect <- Seq(false,true) do
      val b = rom()
      // Wait for V=3, then enable just the late channel before HBlank.
      Array(0xcb,0xa9,1 << channel,0x8d,0x0c,0x42,0xdb).map(_.toByte).copyToArray(b)
      val m = new Machine(Cartridge.parse(b))
      val other = (channel+1)&7
      def configure(n: Int,values: Int*): Unit =
        values.zipWithIndex.foreach((v,i) => m.write(0x4300+16*n+i,v))
      // The setup channel ends immediately. A1T of the late channel
      // points elsewhere so reinitializing it would miss the payload.
      configure(other,0,0,0,1,0x7e)
      configure(channel,if indirect then 64 else 0,0,0,4,0x7e,0,3,0x7e,0,2,1)
      m.wram(0x100) = 0
      m.wram(0x200) = 0
      m.wram(0x201) = 0
      m.wram(0x300) = 0x80.toByte
      m.write(0x2100,15)
      m.ppu.palette(0) = 31
      m.write(0x4209,3)
      m.write(0x420a,0)
      m.write(0x4200,32)
      if setup then m.write(0x420c,1 << other)
      m.frame()
      val label = s"channel=$channel setup=$setup indirect=$indirect"
      val base = 0x4300+16*channel
      assertEquals(m.ppu.pixels(2*512),0xffff0000,label)
      assertEquals(m.ppu.pixels(3*512),if setup then 0xff000000 else 0xffff0000,label)
      assertEquals(m.ppu.r(0),if !setup then 15 else if indirect then 128 else 0,label)
      assertEquals(m.read(base+8) | (m.read(base+9)<<8),if indirect || setup then 0x202 else 0x201,label)
      assertEquals(m.read(base+10),0,label)
  }

  test("Pausing HDMA preserves a held or repeating line until re-enabled") {
    for repeat <- Seq(false,true); pal <- Seq(false,true) do
      val b = rom(pal=pal)
      // Disable at V=1, schedule the next timer, acknowledge TIMEUP,
      // then restore HDMA at V=4 without rewriting any channel state.
      Array(0xcb,0x9c,0x0c,0x42,0xa9,4,0x8d,9,0x42,0xad,0x11,0x42,
        0xcb,0xa9,1,0x8d,0x0c,0x42,0xdb).map(_.toByte).copyToArray(b)
      val m = new Machine(Cartridge.parse(b))
      val table = if repeat then Seq(0x82,15,0,0) else Seq(2,15,1,0,0)
      table.zipWithIndex.foreach((v,i) => m.write(0x200+i,v))
      Seq(0,0,0,2,126).zipWithIndex.foreach((v,i) => m.write(0x4300+i,v))
      m.ppu.palette(0) = 31
      m.write(0x4209,1)
      m.write(0x420a,0)
      m.write(0x4200,32)
      m.write(0x420c,1)
      m.frame()
      for row <- 0 to 6 do
        val red = row < (if repeat then 4 else 5)
        assertEquals(m.ppu.pixels(row*512),if red then 0xffff0000 else 0xff000000,s"$repeat $pal $row")
      assertEquals(m.read(0x4308),table.length)
      assertEquals(m.read(0x430a),0)
  }

  test("NMI sees HDMA from the last visible HBlank but no extra transfer during vblank") {
    for pal <- Seq(false,true); height <- Seq(224,239); indirect <- Seq(false,true); render <- Seq(false,true) do
      val image = rom(pal=pal)
      image(0) = 0xcb.toByte
      image(1) = 0xdb.toByte
      image(0x7ffa) = 0
      image(0x7ffb) = 0x81.toByte
      // Save NTRL and the low byte of A2A or DAS at NMI entry.
      Array(0xad,10,0x43,0x85,0,0xad,if indirect then 5 else 8,0x43,0x85,1,0x40)
        .map(_.toByte).copyToArray(image,0x100)
      val m = new Machine(Cartridge.parse(image))
      m.write(0x2133,if height == 239 then 4 else 0)
      m.ppu.palette(0) = 31
      // Lines 0 through height-1 select full brightness. The final
      // HBlank sets brightness to zero after the last visible pixel.
      val table = if indirect then Seq(127,0,3,height-127,1,3,0x82,2,3,0)
                  else Seq(127,15,height-127,15,0x82,0,7,0)
      table.zipWithIndex.foreach((v,i) => m.write(0x200+i,v))
      Seq(15,15,0,7).zipWithIndex.foreach((v,i) => m.write(0x300+i,v))
      Seq(if indirect then 64 else 0,0,0,2,126,0,0,126).zipWithIndex.foreach((v,i) => m.write(0x4300+i,v))
      m.write(0x420c,1)
      m.write(0x4200,128)
      m.frame(render)
      val label = s"pal=$pal height=$height indirect=$indirect render=$render"
      assertEquals(m.wram(0)&255,0x81,label)
      assertEquals(m.wram(1)&255,if indirect then 3 else 6,label)
      assertEquals(m.read(0x430a),0x81,label)
      assertEquals(m.ppu.r(0),0,label)
      if render then assertEquals(m.ppu.pixels((height-1)*512+255),0xffff0000,label)
  }

  test("HDMA direct and indirect tables run one-shot and repeating lines then terminate") {
    for indirect <- Seq(false,true) do
      val m = new Machine(Cartridge.parse(rom()))
      val table = if indirect then Seq(2,0,3,0x82,1,3,0) else Seq(2,10,0x82,9,7,0)
      table.zipWithIndex.foreach((v,i) => m.write(0x200+i,v))
      m.write(0x200+table.length,0xaa)
      m.write(0x201+table.length,0xbb)
      Seq(10,9,7).zipWithIndex.foreach((v,i) => m.write(0x300+i,v))
      Seq(if indirect then 64 else 0,0,0,2,126,0,0,126).zipWithIndex.foreach((v,i) => m.write(0x4300+i,v))
      m.ppu.palette(0) = 31
      m.write(0x420c,1)
      m.frame()
      // test_hdma.smc checks that the last indirect channel reads one
      // more byte after the terminator, into the high half of DAS.
      assertEquals(m.read(0x4308),table.length+(if indirect then 1 else 0))
      if indirect then
        assertEquals(m.read(0x4305),0)
        assertEquals(m.read(0x4306),0xaa)
      assertEquals(m.read(0x430a),0)
      val top = (0 until 5).map(y => (m.ppu.pixels(512*y) >>> 16) & 255)
      assert(top(0) == top(1) && top(1) > top(2) && top(2) > top(3) && top(3) == top(4),top.toString)
  }
