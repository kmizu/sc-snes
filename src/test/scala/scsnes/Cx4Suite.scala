package scsnes

class Cx4Suite extends munit.FunSuite:
  private def image(): Array[Byte] =
    val b = new Array[Byte](0x20000)
    b(0x7fbf) = 0x10
    b(0x7fd5) = 0x20
    b(0x7fd6) = 0xf3.toByte
    b(0x7fd7) = 7
    b(0x7ffd) = 0x80.toByte
    b(0) = 0x78
    b(1) = 0xdb.toByte
    b

  private def program(b: Array[Byte],page: Int,words: Int*): Unit =
    words.zipWithIndex.foreach { (op,i) =>
      val offset = 0x10000 + 512*page + 2*i
      b(offset) = op.toByte
      b(offset+1) = (op >>> 8).toByte
    }
  private def send(m: Machine,base: Int,bytes: Int*): Unit =
    bytes.zipWithIndex.foreach((v,i) => m.write(base+i,v))
  private def cart(b: Array[Byte]): Machine =
    val m = new Machine(Cartridge.parse(b))
    assertEquals(m.cart.hardware,"CX4")
    send(m,0x7f49,0,128,2,0,0,0)
    m
  private def result(m: Machine,n: Int): Int =
    (0 until 3).map(i => m.read(0x7f80+3*n+i) << (8*i)).sum

  test("HG51B all 1024 synthesized math words match the published CX4 SHA-256") {
    val core = new Hg51b
    val hash = java.security.MessageDigest.getInstance("SHA-256")
    for i <- 0 until 1024 do
      core.execute(0x7400+i)
      core.execute(0x6008)
      core.execute(0xe060)
      for j <- 0 until 3 do hash.update((core.gpr(0) >>> (8*j)).toByte)
    assertEquals(java.util.HexFormat.of.formatHex(hash.digest()),
      "ae8d4d1961b93421ff00b3caa1d0f0ce7783e749772a3369c36b3dbf0d37ef18")
  }

  test("CX4 cache load, signed 48-bit multiply, page calls, skips, IRQ and vectors") {
    val b = image()
    program(b,0,
      0x64f9,0x5900,0x9c03,0x0000, // sign extend -7 and multiply by 3
      0x6002,0xe060,0x6001,0xe061, // low and high halves
      0x6701,0x2a00,              // call page 1
      0x542a,0x2601,0x6400,0xe063,0xfc00)
    program(b,1,0x6405,0x8700,0x84ff,0xe062,0x642a,0x3c00)
    val m = cart(b)
    send(m,0x7f6a,0x34,0x12)
    m.write(0x7f4f,0)
    assertEquals(m.read(0x7f5e) & 64,64)
    m.expansion.run(20)
    assertEquals(m.read(0x7f5e) & 192,192)
    assertEquals(m.read(0xffea),0x34)
    assertEquals(m.read(0xffeb),0x12)
    m.expansion.run(6000)
    assertEquals(m.read(0x7f5e),2)
    assert(m.expansion.irq)
    assertEquals(result(m,0),0xffffeb)
    assertEquals(result(m,1),0xffffff)
    assertEquals(result(m,2),0x0500ff)
    assertEquals(result(m,3),42)
    assertEquals(m.read(0x807fc9),42)
    m.write(0x7f5e,0)
    assert(!m.expansion.irq)
    assertEquals(m.read(0xffea),0)
    m.write(0x7f51,1)
    m.write(0x7f4f,0)
    m.expansion.run(100)
    assertEquals(m.read(0x7f5e),0)
  }

  test("CX4 DMA and local RAM aliases, ROM read wait, packed 24-bit load and store") {
    val b = image()
    program(b,0,
      0x6060,0xe01c,                // DPR = R0
      0x6c00,0x6d01,0x6e02,0x600c,0xe061,
      0xec10,0xed11,0xee12,
      0x6262,0x612e,0x1c00,0xe163,  // MAR = R2, fetch, wait, R3 = MDR
      0x4000,0x612e,0x1c00,0xe164,0xfc00)
    val m = cart(b)
    b(0x18000) = 11
    b(0x18001) = 22
    b(0x18002) = 33
    send(m,0x7f40,0,128,3,3,0,0x20,0x60,0)
    assertEquals(m.read(0x7f5e) & 128,128)
    m.expansion.run(100)
    assertEquals(m.read(0x807022),33)
    send(m,0x7f80,32,0,0)
    send(m,0x7f86,0,128,3)
    m.write(0x7f4f,0)
    m.expansion.run(3000)
    assertEquals(result(m,1),0x21160b)
    assertEquals((0 to 2).map(i => m.read(0x6030+i)).toList,List(11,22,33))
    assertEquals(result(m,3),11)
    assertEquals(result(m,4),22)
  }

  test("CX4 preloaded code survives ROM changes, suspension and lock protection") {
    val b = image()
    program(b,0,0x6411,0xe060,0xfc00)
    program(b,1,0x6422,0xe060,0xfc00)
    val m = cart(b)
    m.write(0x7f48,0)
    m.expansion.run(3000)
    program(b,0,0x6433,0xe060,0xfc00)
    m.write(0x7f55,1)
    m.write(0x7f4f,0)
    m.expansion.run(4000)
    assertEquals(m.read(0x7f5e) & 65,65)
    assertEquals(result(m,0),0)
    m.write(0x7f5d,0)
    m.expansion.run(50)
    assertEquals(result(m,0),17)
    send(m,0x7f4c,3,1,0,0)
    m.expansion.run(3000)
    assertEquals(result(m,0),17)
    send(m,0x7f4c,1,1,0,0)
    m.expansion.run(3000)
    assertEquals(result(m,0),34)
  }

  test("65C816 runs a CX4 program and waits for completion from WRAM") {
    val b = image()
    program(b,0,0x640a,0x9c07,0x0000,0x6002,0xe060,0xfc00)
    val m = cart(b)
    val code = Seq(0xa9,1,0x8d,0x51,0x7f,0x9c,0x4f,0x7f,
      0xad,0x5e,0x7f,0x29,0x40,0xd0,0xf9,0xad,0x80,0x7f,0x85,0x10,0xdb)
    code.zipWithIndex.foreach((v,i) => m.write(0x200+i,v))
    m.cpu.pc = 0x200
    m.frame(false)
    assert(m.cpu.stopped)
    assertEquals(m.read(0x10),70)
  }

  test("HG51B logical operations, shifts, rotates and signed products preserve 24-bit width") {
    val cpu = new Hg51b
    val values = Seq(0,1,0x7fffff,0x800000,0xffffff,0x951bb1,0x43217a)
    val mask = 0xffffff
    def signed(n: Int) = if n <= 0x7fffff then n else n-0x1000000
    for x <- values; y <- values do
      cpu.gpr(0) = x
      cpu.gpr(1) = y
      def check(op: Int,expected: Int): Unit =
        cpu.execute(0x6060)
        cpu.execute(op | 0x61)
        cpu.execute(0xe062)
        assertEquals(cpu.gpr(2),expected & mask,f"opcode $op%04x x=$x%06x y=$y%06x")
      check(0x8000,x+y)
      check(0x8800,y-x)
      check(0x9000,x-y)
      check(0xa000,mask ^ x ^ y)
      check(0xa800,x ^ y)
      check(0xb000,x & y)
      check(0xb800,x | y)
      cpu.execute(0x6060)
      cpu.execute(0x9861)
      cpu.execute(0x6001); cpu.execute(0xe062)
      cpu.execute(0x6002); cpu.execute(0xe063)
      val full = signed(x).toLong*signed(y)
      assertEquals(cpu.gpr(2),(full >> 24).toInt & mask)
      assertEquals(cpu.gpr(3),full.toInt & mask)
      for n <- Seq(0,1,7,8,15,16,23,24) do
        cpu.gpr(1) = n
        check(0xc000,x >>> n)
        check(0xc800,signed(x) >> n)
        check(0xd000,((x.toLong*0x1000001) >>> n).toInt)
        check(0xd800,x << n)
  }
