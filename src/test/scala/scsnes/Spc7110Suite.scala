package scsnes

class Spc7110Suite extends munit.FunSuite:
  private def sample(addr: Int): Int =
    val i = addr & 0xfffff
    ((i*71+35) ^ (i >>> 3) ^ (i*i >>> 6)) & 255

  // 4 KiB streams checked offline against snes9x spc7110dec at 2971061c.
  private val hashes = Seq(
    Seq(0x1bf72550,0xd7a0ae6d,0x8bf3e216,0x9f70b78e),
    Seq(0x97004ae7,0x4a8aedce,0xff6c5406,0x0d4ec2a5),
    Seq(0x6903060f,0x030b65f3,0x112d7bd7,0xe64ee373))
  private val starts = Seq(0,123,65530,1048560)
  for mode <- 0 to 2 do
    test(s"SPC7110 mode $mode range decoding across ROM boundaries") {
      for (addr,expected) <- starts.zip(hashes(mode)) do
        val stream = new Spc7110Decoder(mode,addr,sample)
        val tile = new Array[Int](stream.depth*8)
        var hash = 0
        for _ <- 0 until 4096/tile.length do
          for y <- 0 until 8 do
            val row = stream.row()
            for i <- 0 until stream.depth do
              val dest = if mode == 0 then y else 16*(i/2)+2*y+(i & 1)
              tile(dest) = (row >>> (8*i)) & 255
          tile.foreach(x => hash = 31*hash+x)
        assertEquals(hash,expected,s"stream $addr")
    }

  private def image(rtc: Boolean = false): Array[Byte] =
    val b = new Array[Byte](0x300000)
    b(0xffd5) = 0x3a
    b(0xffd6) = (if rtc then 0xf9 else 0xf5).toByte
    b(0xffd7) = 12
    b(0xffd8) = 3
    b(0xfffd) = 0x80.toByte
    b(0x8000) = 0x78
    b(0x8001) = 0xdb.toByte
    b

  private def send(m: Machine,addr: Int,bytes: Int*): Unit =
    bytes.zipWithIndex.foreach((v,i) => m.write(addr+i,v))
  private def word(m: Machine,addr: Int) = m.read(addr) | (m.read(addr+1) << 8)

  test("SPC7110 HiROM mirrors, DROM window selection, masks and gated battery RAM") {
    val b = image()
    b(0x108010) = 12
    b(0x208010) = 34
    val m = new Machine(Cartridge.parse(b))
    assertEquals(m.cart.hardware,"SPC7110")
    assertEquals(m.read(0x808000),0x78)
    assertEquals(m.read(0xc08000),0x78)
    assertEquals(m.read(0xe08010),12)
    m.write(0x804834,1)
    assertEquals(m.read(0xe08010),34)
    assertEquals(m.read(0xa08010),34)
    m.write(0x4831,1)
    assertEquals(m.read(0xd08010),34)
    m.write(0x4831,4)
    assertEquals(m.read(0xd08010),0)
    m.write(0x206000,55)
    m.write(0x4830,128)
    assertEquals(m.read(0x6000),0)
    m.write(0x806000,67)
    m.write(0x4830,0)
    assertEquals(m.read(0x206000),0)
    m.write(0x4830,128)
    assertEquals(m.read(0x206000),67)
    assert(!m.cart.epson.isDefined)
    b(0xffd5) = 0x30
    assert(!Cartridge.parse(b).spc7110)
  }

  test("SPC7110 mirrors the final MiB of a 3 MiB data ROM independently of program ROM") {
    val b = image().padTo(0x400000,0.toByte)
    for page <- 0 until 3 do b(0x108123+(page << 20)) = (40+page).toByte
    b(0x3fffff) = 99
    b(0x300000) = 77
    val m = new Machine(Cartridge.parse(b))
    for size <- 2 to 3 do
      m.write(0x4834,size)
      for page <- 0 until 8 do
        m.write(0x4831,page)
        val expected = if size == 2 && page >= 4 then 0 else 40+math.min(page & 3,2)
        assertEquals(m.read(0xd08123),expected)
        send(m,0x4811,0x23,0x81,page << 4)
        assertEquals(m.read(0x4810),expected)
      send(m,0x4811,255,255,0x2f)
      assertEquals(List.fill(2)(m.read(0x4810)),List(99,77))
  }

  test("SPC7110 directory and compressed stream both resolve through the last data chip") {
    val b = image().padTo(0x400000,0.toByte)
    for i <- 0 until 65536 do b(0x300000+i) = sample(i).toByte
    for mode <- 0 to 2 do
      val entry = 0x310000+4*mode
      b(entry) = mode.toByte
      b(entry+1) = 0x30
      b(entry+2) = 0
      b(entry+3) = 0
    val m = new Machine(Cartridge.parse(b))
    m.write(0x4834,2)
    send(m,0x4801,0,0,0x31)
    for mode <- 0 to 2 do
      send(m,0x4804,mode,0,0)
      m.expansion.run(21)
      val hash = (0 until 4096).foldLeft(0)((h,_) => 31*h+m.read(0x500000))
      assertEquals(hash,hashes(mode).head)
  }

  test("SPC7110 indirect read prefetch, signed step, adjust updates and pointer wrap") {
    val b = image()
    for i <- 0 to 255 do b(0x100000+i) = i.toByte
    val m = new Machine(Cartridge.parse(b))
    send(m,0x4811,13,0,0)
    assertEquals(m.read(0x4810),13)
    assertEquals(m.read(0x4810),14)
    send(m,0x4814,0xfe,255,0xfd,255,0x1f)
    assertEquals(m.read(0x4810),13)
    assertEquals(m.read(0x4810),10)
    assertEquals(word(m,0x4814),0xfff8)
    m.write(0x4818,0x68)
    assertEquals(m.read(0x481a),0)
    assertEquals(m.read(0x4810),7)
    m.write(0x4818,0x28)
    m.write(0x4814,0xf0)
    assertEquals(word(m,0x4811),0xfff8)
    assertEquals(m.read(0x4813),255)
    m.write(0x4818,0x40)
    send(m,0x4814,10,0)
    assertEquals(m.read(0x4810),2)
  }

  test("SPC7110 directory, row seek, stride and DMA through bank 50") {
    val b = image()
    for i <- 0 until 65536 do b(0x100000+i) = sample(i).toByte
    for mode <- 0 to 2 do b(0x110004+4*mode) = mode.toByte
    val m = new Machine(Cartridge.parse(b))
    send(m,0x4801,0,0,1)
    for mode <- 0 to 2 do
      send(m,0x4804,1+mode,0,0)
      assertEquals(m.read(0x480c),0)
      m.expansion.run(22)
      assertEquals(m.read(0x480c),128)
      send(m,0x4809,0,16)
      send(m,0x4300,0,0x80,0,0,0x50,0,16)
      m.write(0x420b,1)
      val actual = m.wram.slice(mode*4096,(mode+1)*4096).foldLeft(0)((h,v) => 31*h+(v & 255))
      assertEquals(actual,hashes(mode).head)
      assertEquals(word(m,0x4809),0)
      m.read(0x4800)
      assertEquals(word(m,0x4809),65535)
    m.write(0x480b,3)
    m.write(0x4807,2)
    send(m,0x4804,1,2,0)
    m.expansion.run(21)
    assertEquals(List.fill(4)(m.read(0x4800)),List(0,0x74,0x40,3))
    m.write(0x4807,0)
    m.write(0x4806,0)
    m.expansion.run(21)
    assertEquals(List.fill(9)(m.read(0x4800)),List.fill(9)(0))
    b(0x110010) = 3
    send(m,0x4804,4,0,0)
    m.expansion.run(44)
    assertEquals(m.read(0x480c),0)
  }

  test("SPC7110 unsigned/signed ALU, busy bit, zero divisor and signed overflow") {
    val m = new Machine(Cartridge.parse(image()))
    def result = word(m,0x4828) | (word(m,0x482a) << 16)
    send(m,0x4820,255,255,0,0,255,255)
    assertEquals(m.read(0x482f) & 128,128)
    m.expansion.run(31)
    assertEquals(result,0xfffe0001)
    assertEquals(m.read(0x482f) & 128,0)
    send(m,0x4822,255,255)
    send(m,0x4826,2,0)
    m.expansion.run(41)
    assertEquals(result,0x7fffffff)
    assertEquals(word(m,0x482c),1)
    m.write(0x482e,1)
    send(m,0x4820,249,255,255,255,3,0)
    m.expansion.run(31)
    assertEquals(result,-21)
    send(m,0x4826,3,0)
    m.expansion.run(41)
    assertEquals(result,-2)
    assertEquals(word(m,0x482c),65535)
    send(m,0x4826,0,0)
    m.expansion.run(41)
    assertEquals(result,0)
    assertEquals(word(m,0x482c),65529)
    send(m,0x4820,0,0,0,128,0,0,255,255)
    m.expansion.run(41)
    assertEquals(result,Int.MinValue)
  }

  private def time(n: Long) =
    java.time.Clock.fixed(java.time.Instant.ofEpochSecond(n),java.time.ZoneOffset.UTC)

  private def select(m: Machine,op: Int,start: Int): Unit =
    m.write(0x4840,0)
    m.write(0x4840,1)
    m.write(0x4841,op)
    assertEquals(m.read(0x4842),0)
    m.expansion.run(82)
    assertEquals(m.read(0x4842),128)
    m.write(0x4841,start)
    m.expansion.run(82)

  private def clockWrite(m: Machine,start: Int,digits: Int*): Unit =
    select(m,3,start)
    digits.foreach { v =>
      m.write(0x4841,v)
      m.expansion.run(82)
    }
    m.write(0x4840,0)
  private def clockRead(m: Machine,start: Int,n: Int): List[Int] =
    select(m,12,start)
    val values = List.fill(n) {
      val value = m.read(0x4841)
      m.expansion.run(82)
      value
    }
    m.write(0x4840,0)
    values

  test("RTC-4513 serial BCD, address wrap, leap day and persisted elapsed time") {
    val b = image(true)
    val m = new Machine(Cartridge.parse(b))
    m.cart.epson.get.clock = time(10)
    clockWrite(m,0,9,5,9,5,3,2,8,2,2,0,4,2,3,2,1,4)
    assertEquals(clockRead(m,14,4),List(1,4,9,5))
    val dir = java.nio.file.Files.createTempDirectory("scsnes-rtc4513")
    try
      assert(m.cart.clockDirty)
      m.cart.save(dir)
      assert(!m.cart.clockDirty)
      val other = new Machine(Cartridge.parse(b))
      other.cart.epson.get.clock = time(12)
      other.cart.restore(dir)
      assertEquals(clockRead(other,0,13),List(1,0,0,0,0,0,9,2,2,0,4,2,4))
      select(other,12,3)
      other.cart.epson.get.clock = time(13)
      assertEquals(other.read(0x4841),8)
      assertEquals(clockRead(other,3,1),List(0))
    finally
      for ext <- List(".srm",".rtc") do java.nio.file.Files.deleteIfExists(dir.resolve(m.cart.id+ext))
      java.nio.file.Files.delete(dir)
  }

  test("RTC-4513 hold, stop, 30 second rounding, 12-hour conversion and calendar RAM") {
    val m = new Machine(Cartridge.parse(image(true)))
    val rtc = m.cart.epson.get
    rtc.clock = time(20)
    clockWrite(m,0,0,3,9,5,1,1,4,5,9,7,2,7,4,1,1,4)
    rtc.clock = time(30)
    assertEquals(clockRead(m,0,2),List(0,3))
    clockWrite(m,13,0)
    assertEquals(clockRead(m,0,2),List(1,3))
    clockWrite(m,13,8)
    clockWrite(m,15,2)
    rtc.clock = time(100)
    assertEquals(clockRead(m,0,6),List(0,0,0,0,2,5))
    clockWrite(m,15,4)
    rtc.clock = time(86500)
    assertEquals(clockRead(m,4,9),List(2,1,4,5,9,7,2,7,5))
  }

  test("SPC7110 division continues while DRAM refresh or HDMA stalls the CPU") {
    for (padding,hdma,expected) <- Seq((20,false,128),(22,false,0),(58,false,128),(58,true,0)) do
      val b = image()
      // First fetch at 186, then 14 clocks per NOP. The two 30-clock accesses straddle refresh at
      // 536 or the HDMA request at 1104 (including HDMA table setup).
      val code = Seq.fill(padding)(0xea) ++ Seq(0x9c,0x27,0x48,0xad,0x2f,0x48,0x85,0x20,0xdb)
      code.zipWithIndex.foreach((v,i) => b(0x8000+i) = v.toByte)
      val m = new Machine(Cartridge.parse(b))
      if hdma then
        send(m,0x100,1,0x80,0)
        send(m,0x4300,0,0,0,1,0x7e)
        m.write(0x420c,1)
      m.frame(false)
      assert(m.cpu.stopped)
      assertEquals(m.read(0x20),expected,s"padding=$padding hdma=$hdma")
  }

  test("RTC serial handshake includes DMA alignment and channel setup clocks") {
    for enabled <- Seq(false,true) do
      val b = image(true)
      val code = Seq(0xa2,if enabled then 1 else 0,0xa9,3,0x8d,0x41,0x48,
        0x8e,0x0b,0x42,0xad,0x42,0x48,0x85,0x20,0xdb)
      code.zipWithIndex.foreach((v,i) => b(0x8000+i) = v.toByte)
      val m = new Machine(Cartridge.parse(b))
      m.write(0x4840,1)
      send(m,0x4300,0,0,0,1,0x7e,1,0)
      m.frame(false)
      assert(m.cpu.stopped)
      assertEquals(m.read(0x20),if enabled then 128 else 0)
  }

  test("Synthetic 65C816 cartridge polls SPC7110 status and transfers data without host intervention") {
    val b = image()
    val code = Seq(
      0xa9,1,0x8d,3,0x48,        // directory at $010000
      0x9c,4,0x48,0x9c,6,0x48,   // select entry 0, start decompression
      0xad,12,0x48,0x10,0xfb,    // wait ready
      0xad,0,0x48,0x85,0x20,     // save first byte
      0xa9,7,0x8d,0x20,0x48,
      0xa9,9,0x8d,0x24,0x48,
      0x9c,0x25,0x48,
      0xad,0x2f,0x48,0x30,0xfb,  // wait for multiplier
      0xad,0x28,0x48,0x85,0x21,0xdb)
    code.zipWithIndex.foreach((v,i) => b(0x8000+i) = v.toByte)
    for i <- 0 until 32 do b(0x100000+i) = sample(i).toByte
    val m = new Machine(Cartridge.parse(b))
    m.frame()
    assert(m.cpu.stopped)
    assertEquals(m.read(0x20),0x23)
    assertEquals(m.read(0x21),63)
  }
