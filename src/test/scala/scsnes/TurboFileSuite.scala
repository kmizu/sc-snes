package scsnes

import java.nio.file.{Files,Path}

class TurboFileSuite extends munit.FunSuite:
  private class Cable(port: Int,path: Option[Path] = None):
    val rom = new Array[Byte](65536)
    rom(0x7fd5) = 32
    rom(0x7fd7) = 6
    rom(0x7ffd) = 0x80.toByte
    rom(0) = 0xdb.toByte
    val m = new Machine(Cartridge.parse(rom))
    val twin = new TurboFileTwin(path)
    m.ports(port).storage = twin
    m.ports(port).kind = DeviceKind.TurboFile
    def read() = m.read(0x4016+port) & 3
    def line(bit: Int): Unit = m.write(0x4201,(bit & 1) << (6+port))
    def high(): Unit = m.write(0x4016,1)
    def low(): Unit = m.write(0x4016,0)
    def send(value: Int = 0,n: Int = 0): Unit =
      high()
      for i <- 0 until n do
        line(value >>> i)
        read()
      low()
    def report() = (1 to 32).foldLeft(0)((v,_) => (v << 1) | (read() & 1))
    def begin(cmd: Int,address: Int): Int =
      send((address << 8) | cmd,28)
      val status = report()
      send()
      status
    def receive(): Int =
      send()
      (0 until 8).foldLeft(0)((v,i) => v | (((read() >> 1)^1) << i))
    def unlock(): Unit =
      send(0,15)
      read()
    def legacy(value: Int,writing: Boolean): Int =
      var result = 0
      for i <- 0 until 8 do
        val bit = read() >> 1
        result |= bit << i
        high()
        line(if writing then value >> i else bit)
        low()
      result

  test("STF reports on D0, inverts D1 and wraps after 128 KiB on either port"):
    for port <- 0 to 1 do
      val c = new Cable(port)
      c.send()
      assertEquals(c.report(),0x000efe00)
      assertEquals(c.read() & 1,1)
      assertEquals(c.begin(0x75,0x1ffff),0x000efe80)
      assertEquals(c.report(),0x000efe80)
      c.send(0x53,8)
      assertEquals(c.report(),0x000efe00)
      c.send(0x1a6,9)
      c.send()
      assertEquals(c.begin(0x24,0x1ffff),0x000efe40)
      assertEquals(c.receive(),0x53)
      // The first transmitted bit falls out of the 8-bit shift register.
      assertEquals(c.receive(),0xd3)
      assertEquals(c.read() >> 1,0)
      c.send(0,1)
      assertEquals(c.report(),0x000efe00)
      c.twin.protectedMode = true
      assertEquals(c.begin(0x75,0),0x000efe90)
      c.send(0,8)
      c.send()
      c.begin(0x24,0)
      assertEquals(c.receive(),0xd3)

  test("TFII reports the live lock state and STF identification survives automatic polling"):
    val c = new Cable(1)
    c.m.write(0x4200,1)
    c.m.frame(false)
    assertEquals(c.m.read(0x421a) | (c.m.read(0x421b)<<8),14)
    assertEquals((1 to 16).foldLeft(0)((v,_) => (v<<1) | (c.read() & 1)),0xfe00)
    c.twin.select(1)
    c.send(0,15)
    assertEquals(c.report(),0x001effff)
    c.send(0,1)
    assertEquals(c.report(),0x000effff)

  test("TFII unlock, bit stepping, write protection and persistence across ROM sessions"):
    val dir = Files.createTempDirectory("sc-snes-twin")
    val file = dir.resolve("test.sav")
    try
      val a = new Cable(1,Some(file))
      a.begin(0x75,1234)
      a.send(0x62,8)
      a.send()
      for bank <- 1 to 4 do
        a.twin.select(bank)
        a.send()
        assertEquals(a.report(),0x000effff)
        a.unlock()
        a.legacy(bank*17,true)
      a.twin.save()
      assertEquals(Files.size(file),163840L)
      val b = new Cable(0,Some(file))
      b.begin(0x24,1234)
      assertEquals(b.receive(),0x62)
      b.twin.protectedMode = true
      for bank <- 1 to 4 do
        b.twin.select(bank)
        b.unlock()
        assertEquals(b.legacy(0,true),bank*17)
        b.send(0,1)
        b.read()
        b.unlock()
        assertEquals(b.legacy(0,false),bank*17)
    finally
      Files.deleteIfExists(file)
      Files.deleteIfExists(dir)

  test("An invalid shared image cannot be silently replaced by a game write"):
    val path = Files.createTempFile("sc-snes-twin-invalid",".sav")
    try
      Files.write(path,Array[Byte](1,2,3))
      val c = new Cable(1,Some(path))
      c.begin(0x75,0)
      intercept[IllegalArgumentException](c.send(0,8))
      c.twin.save()
      assertEquals(Files.readAllBytes(path).toList,List[Byte](1,2,3))
    finally Files.deleteIfExists(path)

  test("STF ignores invalid commands and cancels an immediate write without a priming pulse"):
    val c = new Cable(1)
    assertEquals(c.begin(0x74,0),0x000efe00)
    c.send(0x75,28)
    c.send(0,8)
    assertEquals(c.report(),0x000efe00)
    c.begin(0x24,0)
    assertEquals(c.receive(),255)
