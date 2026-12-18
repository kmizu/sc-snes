package scsnes

import java.nio.file.{Files,Path}
import java.nio.charset.StandardCharsets
import java.time.{Clock,Instant,ZoneOffset}
import java.util.zip.{ZipEntry,ZipOutputStream}
import scala.util.Using

class SatellaviewSuite extends munit.FunSuite:
  private def temp(body: Path => Unit): Unit =
    val dir = Files.createTempDirectory("sc-snes-bs")
    try body(dir)
    finally
      Using.resource(Files.walk(dir)) { paths =>
        paths.sorted(java.util.Comparator.reverseOrder()).forEach(p => Files.delete(p))
      }

  test("SoundLink advances muted, clips stereo independently, drains at EOF and resets with the receiver"):
    temp { root =>
      import javax.sound.sampled.*
      val dir = Files.createDirectory(root.resolve("satellaview"))
      val bytes = java.nio.ByteBuffer.allocate(9000*4).order(java.nio.ByteOrder.LITTLE_ENDIAN)
      for i <- 0 until 9000 do bytes.putShort(i.toShort).putShort((-i).toShort)
      val format = new AudioFormat(32000f,16,2,true,false)
      Using.resource(new AudioInputStream(new java.io.ByteArrayInputStream(bytes.array()),format,9000)) { in =>
        AudioSystem.write(in,AudioFileFormat.Type.WAVE,dir.resolve("soundlink.wav").toFile)
      }
      val receiver = new BsReceiver(dir)
      val d = new Dsp(new Array[Int](65536))
      val pcm = java.nio.ByteBuffer.wrap(d.pcm).order(java.nio.ByteOrder.LITTLE_ENDIAN)
      try
        assertEquals(receiver.read(0x2197),128)
        receiver.write(0x2195,255)
        assertEquals(receiver.read(0x2195),0)
        assertEquals(receiver.read(0x2196),16)
        d.samples = 500
        for _ <- 1 to 17 do receiver.mix(d,0)
        assertEquals(pcm.getInt(0),0)
        receiver.write(0x2197,0x41)
        pcm.putShort(4,30000.toShort).putShort(6,(-30000).toShort)
        receiver.mix(d,0)
        assertEquals(pcm.getShort(0).toInt,8500)
        assertEquals(pcm.getShort(2).toInt,-8500)
        assertEquals(pcm.getShort(4).toInt,32767)
        assertEquals(pcm.getShort(6).toInt,-32768)
        receiver.mix(d,0)
        assertEquals(pcm.getShort(0).toInt,8500)
      finally receiver.close()

      val path = Files.write(root.resolve("test.bs"),pack())
      Files.write(root.resolve("BS-X.bin"),bios)
      val m = new Machine(Cartridge.load(path,root))
      try
        assertEquals(m.read(0x2197),128)
        m.write(0x2197,0)
        m.frame(false)
        val output = java.nio.ByteBuffer.wrap(m.apu.dsp.pcm).order(java.nio.ByteOrder.LITTLE_ENDIAN)
        assertEquals(output.getShort(400).toInt,100)
        assertEquals(output.getShort(402).toInt,-100)
      finally m.closeReceiver()
    }

  test("MN88821 clocks MSB first, aborts on deselect and switches between synchronized stereo broadcasts"):
    temp { root =>
      import javax.sound.sampled.*
      val format = new AudioFormat(32000f,16,2,true,false)
      for (name,base) <- Seq("soundlink.wav" -> 100,"soundlink34.wav" -> 200) do
        val wave = Array.tabulate[Byte](128)(i => if i%2 == 0 then (base+i/4).toByte else 0)
        Using.resource(new AudioInputStream(new java.io.ByteArrayInputStream(wave),format,32)) { in =>
          AudioSystem.write(in,AudioFileFormat.Type.WAVE,root.resolve(name).toFile)
        }
      val r = new BsReceiver(root)
      val d = new Dsp(new Array[Int](65536))
      d.samples = 1
      def sample(): Int =
        java.util.Arrays.fill(d.pcm,0.toByte)
        r.mix(d,0)
        d.pcm(0) & 255
      def send(word: Int,n: Int = 16): Int =
        r.write(0x2199,64)
        var result = 0
        for i <- 0 until n do
          val bit = ((word >> (n-1-i)) & 1)*128
          r.write(0x2199,bit)
          r.write(0x2199,bit+1)
          r.write(0x2199,bit+1)
          result = result*2 + (r.read(0x2199) >> 7)
        r.write(0x2199,64)
        result
      try
        r.write(0x2197,0)
        assertEquals(send(0x88),65535)
        assertEquals(sample(),100)
        r.write(0x2194,1)
        assertEquals(send(0,24),0xe00000)
        send(0x88,15)
        assertEquals(sample(),101)
        send(0x0088)
        assertEquals(sample(),202)
        send(0x0180)
        assertEquals(sample(),203)
        send(0)
        assertEquals(sample(),104)
      finally r.close()
    }

  test("SPR-BSA EEPROM identification, sequential read, programming, busy, protection and power cycle"):
    temp { root =>
      var r = new BsReceiver(root)
      def pins(v: Int): Unit = r.write(0x2198,v)
      def shift(n: Int,v: Int = 0): Int =
        var reply = 0
        for i <- (0 until n).reverse do
          val input = 64 | (((v >> i) & 1) << 7)
          pins(input)
          pins(input+1)
          pins(input+1)
          reply = (reply << 1) | (r.read(0x2198) >> 7)
        reply
      def send(cmd: Int,data: Int = -1): Unit =
        pins(0)
        shift(9,cmd)
        if data >= 0 then shift(16,data)
        pins(0)
      def read(addr: Int): Int =
        pins(0)
        r.run(100000)
        assertEquals(shift(9,0x180+addr) & 1,0)
        shift(16)
      try
        assertEquals(read(0),0x4242)
        assertEquals(shift(16),0x5353)
        assertEquals(shift(16),0x4141)
        assertEquals(read(12),("BSA000000000".map(_.toInt).sum & 255)*257)
        send(0x160,42)
        assertEquals(read(32),65535)
        send(0x130)
        send(0x140,0)
        assertEquals(read(0),0x4242)
        send(0x160,0xabc1)
        pins(64)
        assertEquals(r.read(0x2198) & 128,0)
        r.run(100000)
        assertEquals(r.read(0x2198) & 128,128)
        r.close()
        r = new BsReceiver(root)
        send(0x1e0)
        assertEquals(read(32),0xabc1)
        send(0x130)
        send(0x1e0)
        assertEquals(read(32),65535)
        send(0x110,0x1234)
        assertEquals(read(63),0x1234)
        assertEquals(shift(16),0x4242)
        send(0x100)
        send(0x120)
        assertEquals(read(32),0x1234)
        send(0x130)
        send(0x120)
        assertEquals(read(32),65535)
        assertEquals(read(0),0x4242)
      finally r.close()
    }

  test("Receiver settings gate both streams independently of status activity and preserve queued packets"):
    temp { root =>
      val r = new BsReceiver(root)
      val tick = 21477272/600
      try
        for port <- List(0x218b,0x218c,0x2191,0x2192) do r.write(port,1)
        r.run(tick)
        assertEquals(r.read(0x2196),16)
        r.write(0x2194,2)
        r.run(tick)
        assertEquals(r.read(0x2196),25)
        assertEquals(r.read(0x2196),25)
        for port <- List(0x218a,0x2190) do assertEquals(r.read(port),0)
        r.write(0x2194,1)
        r.run(tick)
        assertEquals(r.read(0x2196),16)
        r.write(0x2194,12)
        r.run(21477272)
        for port <- List(0x218a,0x2190) do assertEquals(r.read(port),1)
        for port <- List(0x218b,0x2191) do assertEquals(r.read(port),144)
        for port <- List(0x218c,0x2192); _ <- 1 to 22 do r.read(port)
        r.run(21477272)
        for port <- List(0x218a,0x2190) do assertEquals(r.read(port),0)
      finally r.close()
    }

  private def code(bytes: Array[Byte],at: Int,data: Int*): Unit =
    data.iterator.map(_.toByte).copyToArray(bytes,at)
  private def bios: Array[Byte] =
    val b = new Array[Byte](0x100000)
    "Satellaview BS-X     ".getBytes(StandardCharsets.US_ASCII).copyToArray(b,0x7fc0)
    code(b,0x7fd5,0x30,0xe5)
    code(b,0x7ffc,0,0x81)
    // Hide the high BIOS mirror and select LoROM for flash, then start it.
    code(b,0x100,0xa9,0,0x8f,0,0x50,8,0x8f,0,0x50,2,0xa9,0x80,0x8f,0,0x50,14,0x5c,0,0x82,0x80)
    b

  private def pack(hi: Boolean = false): Array[Byte] =
    val b = Array.fill[Byte](0x100000)(-1)
    val base = if hi then 0x8000 else 0
    "BS TEST         ".getBytes(StandardCharsets.US_ASCII).copyToArray(b,base+0x7fc0)
    code(b,base+0x7fd6,0x30,0x50,if hi then 0x21 else 0x20,0x80,0x33,2)
    code(b,base+0x7ffc,0,0x82)
    // Write both SRAM and PSRAM, then wait for inspection.
    code(b,base+0x200,0xa9,0x5a,0x8f,0x67,0x55,0x13,0x8f,0,0,0x70,0xdb)
    b

  private def withPack(body: (Path,Cartridge) => Unit): Unit = temp { dir =>
    Files.write(dir.resolve(BsMedia.file),bios)
    val file = Files.write(dir.resolve("game.bs"),pack())
    body(dir,Cartridge.load(file,dir))
  }

  test("65C816 boots in the BS-X BIOS, commits MCC and jumps into the high pack mirror") {
    withPack { (dir,c) =>
      val m = new Machine(c)
      assertEquals(c.hardware,"Satellaview BS-X")
      assertEquals(c.ram.length,32768)
      assertEquals(m.read(0x808100),0xa9)
      m.frame(false)
      assert(m.cpu.stopped)
      assertEquals(m.read(0x135567),0x5a)
      assertEquals(m.read(0x1b5567),0x5a)
      assertEquals(m.read(0x608000),0x5a)
      assertEquals(m.read(0x008100),0xa9)
      assertEquals(m.read(0x808100),255)
      assertEquals(m.read(0x808200),0xa9)
      val reset = new Machine(c)
      assertEquals(reset.read(0x808100),0xa9)
      assertEquals(reset.read(0x700000),0)
      assertEquals(reset.read(0x135567),0x5a)
      c.save(dir)
      val base = Cartridge.load(dir.resolve(BsMedia.file),dir)
      base.restore(dir)
      val empty = new Machine(base)
      assertEquals(empty.read(0x135567),0x5a)
      empty.write(0,0xd7)
      assertEquals(empty.read(0xc00002),0xd7)
    }
  }

  test("MCC only commits on bit 7 and selects independent halves and all four PSRAM pages") {
    withPack { (_,c) =>
      val m = new Machine(c)
      def set(n: Int,on: Boolean) = m.write((n << 16)+0x5abc,if on then 0x80 else 0)
      set(7,false)
      set(8,false)
      set(9,false)
      set(4,true)
      set(14,false)
      assertEquals(m.read(0x075000),128)
      assertEquals(m.read(0x085000),128)
      set(14,true)
      assertEquals(m.read(0x075000),0)
      assertEquals(m.read(0x0e5000),0)
      m.write(0x206000,0x75)
      assertEquals(m.read(0x740000),0x75)
      for hi <- Seq(true,false); page <- 0 to 3 do
        set(2,hi)
        set(5,(page&1)!=0)
        set(6,page>=2)
        set(14,true)
        val bank = if hi then page*16 else page*32
        val a = (bank << 16)+0x8345
        m.write(a,0x30+page)
        assertEquals(m.read(a | 0x800000),0x30+page)
        if hi then assertEquals(m.read(a+0x400000),0x30+page)
        else assertEquals(m.read(0x700345),0x30+page)
      set(4,false)
      set(14,true)
      assertEquals(m.read(0xe08345),255)
      m.write(0x7e8345,0x14)
      assertEquals(m.read(0x7e8345),0x14)
      assertEquals(m.read(0x608345),0x33)
    }
  }

  test("BS flash lock status refresh never erases the pack or dirties a save") {
    val image = Array.tabulate[Byte](0x100000)(i => i.toByte)
    val pack = new BsMemory(image)
    def cmd(bytes: Int*) = bytes.foreach(pack.write(0,_,true))
    cmd(0x97,0xd0)
    assert(!pack.dirty)
    assert(pack.data.sameElements(image))
    cmd(0x77)
    pack.write(0x10000,0xd0,true)
    pack.reset()
    cmd(0x97,0xd0,0x71)
    assertEquals(pack.read(2),0xc0)
    assertEquals(pack.read(0x10002),0x80)
    assertEquals(pack.read(10),0)
    assert(!pack.dirty)
    cmd(0x20)
    pack.write(0x10000,0xd0,true)
    cmd(0x97,0xd0,0x71)
    assertEquals(pack.read(0x10002),0xc0)
    assertEquals(pack.data(0x10000),(-1).toByte)
    assertEquals(pack.data(0),0.toByte)
  }

  test("BS lock-only saves and erase history follow the pack across restarts") {
    withPack { (dir,c) =>
      val key = c.pack.get.id
      val file = dir.resolve(key+".bsmeta")
      val flash = dir.resolve(key+".bsflash")
      def reopen() =
        val next = Cartridge.pair(dir.resolve(BsMedia.file),dir.resolve("game.bs"),dir)
        next.restore(dir)
        next
      def bus(cart: Cartridge) =
        val m = new Machine(cart)
        for bank <- Seq(12,13,14) do m.write((bank << 16) | 0x5000,128)
        m
      val m = bus(c)
      m.write(0xc00000,0x77)
      m.write(0xcf0000,0xd0)
      c.save(dir)
      assert(Files.exists(file))
      assert(!Files.exists(flash))
      val next = reopen()
      val n = bus(next)
      Seq(0x97,0xd0,0x71).foreach(n.write(0xc00000,_))
      assertEquals(n.read(0xcf0002),0x80)
      assertEquals(n.read(0xce0002),0xc0)
      for i <- 1 to 2 do
        n.write(0xc00000,0x20)
        n.write(0xcf0000,0xd0)
      next.save(dir)
      assertEquals(Files.size(flash),pack().length.toLong)
      val restored = bus(reopen())
      def command(bytes: Int*) = bytes.foreach(restored.write(0xc00000,_))
      command(0x97,0xd0,0x71)
      assertEquals(restored.read(0xcf0002),0xc0)
      command(0x99,0xd0,0x72,0x75)
      assertEquals((0 to 3).map(i => restored.read(0xc0ffd8+i)).toList,List(2,0,0,128))
      assertEquals(restored.read(0xc0ffd0),0)
      Files.write(file,Array[Byte](1))
      intercept[IllegalArgumentException](reopen())
      Files.delete(file)
      assert(reopen().pack.get.data.sameElements(Files.readAllBytes(flash)))
    }
  }

  test("MCC command gate and external lock override are independent across erase and reset") {
    withPack { (dir,c) =>
      val m = new Machine(c)
      def gate(commands: Int,overrideLocks: Int): Unit =
        m.write(0x0c5000,commands)
        m.write(0x0d5000,overrideLocks)
        m.write(0x0e5000,128)
      def cmd(seq: Int*) = seq.foreach(m.write(0xc00000,_))
      def program(addr: Int,v: Int): Unit =
        cmd(0x40)
        m.write(addr,v)
        cmd(0xff)
      val a = 0xc11234
      val b = 0xc21234
      gate(128,128)
      program(a,0x5a)
      program(b,0x5a)
      cmd(0x77)
      m.write(b,0xd0)
      c.save(dir)
      val reopened = Cartridge.load(dir.resolve("game.bs"),dir)
      reopened.restore(dir)
      val n = new Machine(reopened)
      n.write(0x0c5000,128)
      n.write(0x0e5000,128)
      def send(seq: Int*) = seq.foreach(n.write(0xc00000,_))
      send(0x10)
      n.write(a,0)
      send(0xff)
      assertEquals(n.read(a),0x5a)
      send(0x50,0x97,0xd0,0x10)
      n.write(a,0x0f)
      send(0x10)
      n.write(b,0x0f)
      send(0x71)
      assertEquals(n.read(0xc10002),0xc0)
      assertEquals(n.read(0xc20002),0xa0)
      send(0xff)
      assertEquals(n.read(a),10)
      assertEquals(n.read(b),0x5a)
      send(0x50,0xa7,0xd0,0xff)
      assertEquals(n.read(a),255)
      assertEquals(n.read(b),0x5a)
      n.write(0x0c5000,0)
      n.write(0x0d5000,128)
      n.write(0x0e5000,128)
      send(0x20)
      n.write(b,0xd0)
      assertEquals(n.read(b),0x5a)
      n.write(0x0c5000,128)
      n.write(0x0e5000,128)
      send(0x20)
      n.write(b,0xd0)
      send(0xff)
      assertEquals(n.read(b),255)
    }
  }

  test("BS word programming toggles A0 within the last word and treats command bytes as data") {
    for first <- 0 to 1; last <- 0 to 1 do
      val p = new BsMemory(Array.fill[Byte](0x20000)(-1))
      def word(writable: Boolean): Unit =
        p.write(0,0xfb,writable)
        p.write(first,0x97,writable)
        p.write(0xfffe+last,0xd0,writable)
        p.write(0,0xff,writable)
      word(false)
      assert(!p.needsSave)
      word(true)
      assertEquals(p.read(0xfffe+(first^last)),0x97)
      assertEquals(p.read(0xfffe+(first^last^1)),0xd0)
      assertEquals(p.read(0x10000),255)
  }

  test("BS page program checks each sector and skips locked sectors in erase history") {
    val p = new BsMemory(Array.fill[Byte](0x20000)(-1))
    def cmd(bytes: Int*) = bytes.foreach(p.write(0,_,false))
    p.write(0,0x77,true)
    p.write(0x10000,0xd0,true)
    cmd(0x97,0xd0,0xe0,1,0)
    p.write(255,0x12,false)
    p.write(0,0x34,false)
    cmd(0x0c,1)
    p.write(0xffff,0,false)
    cmd(0x71)
    assertEquals(p.read(2),0xc0)
    assertEquals(p.read(0x10002),0xa0)
    cmd(0xff)
    assertEquals(p.read(0xffff),0x12)
    assertEquals(p.read(0x10000),255)
    cmd(0x50,0xa7,0xd0,0x99,0xd0,0x72,0x75)
    assertEquals(p.read(0),1)
    assertEquals(p.read(8),0)
  }

  test("BS flash page buffers isolate command bytes and wrap across a sector boundary") {
    val pack = new BsMemory(Array.fill[Byte](0x100000)(-1))
    def cmd(bytes: Int*) = bytes.foreach(pack.write(0,_,true))
    val bytes = List(0xff,0x97,0xd0,0x10)
    cmd(0xe0,3,0)
    bytes.zipWithIndex.foreach((v,i) => pack.write(254+i,v,true))
    cmd(0x72,0x74)
    pack.write(0xfe,0x44,true)
    cmd(0x75)
    assertEquals(pack.read(0xfffe),0x44)
    cmd(0x72,0x75)
    assertEquals((0 until 4).map(i => pack.read(254+i)).toList,bytes)
    assert(!pack.dirty)
    cmd(0x0c)
    pack.write(0xffff,0,true)
    pack.write(0xfffe,3,true)
    cmd(0x71)
    assertEquals(pack.read(4)&1,1)
    cmd(0xff)
    assertEquals((0 until 4).map(i => pack.read(0xfffe+i)).toList,bytes)
    assertEquals(pack.read(0x10002),255)
    cmd(0x0c,0)
    pack.write(0x200fe,0,false)
    assertEquals(pack.read(0)&16,16)
    cmd(0xff)
    assertEquals(pack.read(0x200fe),255)
  }

  test("MCC exposes flash IDs and transfers a wrapped page through mirrored banks") {
    withPack { (dir,c) =>
      val m = new Machine(c)
      def cmd(bytes: Int*) = bytes.foreach(m.write(0xc00000,_))
      for bank <- Seq(12,13,14) do m.write((bank << 16) | 0x5000,128)
      cmd(0x90)
      assertEquals(m.read(0xc00000),0xb0)
      assertEquals(m.read(0xc00001),0xa8)
      cmd(0xe0,0,1)
      for i <- 0 to 256 do m.write(0xc10000+i,if i == 256 then 0x42 else i)
      cmd(0x0c,0)
      m.write(0xc12000,1)
      cmd(0x97,0xd0,0xff)
      assertEquals(m.read(0xd12000),0x42)
      assertEquals(m.read(0xd12001),1)
      assertEquals(m.read(0xd120fe),254)
      assertEquals(m.read(0xd12100),0x42)
      assertEquals(m.read(0xd12101),255)
      c.save(dir)
      val saved = Files.readAllBytes(dir.resolve(c.pack.get.id+".bsflash"))
      assertEquals(saved(0x12000),0x42.toByte)
      assert(Files.readAllBytes(dir.resolve("game.bs")).sameElements(pack()))
    }
  }

  test("flash ID, write protection, one-way programming, sector erase, chip erase and independent saves") {
    withPack { (dir,c) =>
      val m = new Machine(c)
      def command(seq: Int*) = seq.foreach(m.write(0xc00000,_))
      def program(addr: Int,value: Int): Unit =
        command(0x10)
        m.write(addr,value)
        command(0x70)
      m.write(0x0c5000,128)
      m.write(0x0e5000,128)
      command(0x38,0xd0,0x71)
      assertEquals(m.read(0xc00002)&128,128)
      command(0x72,0x75)
      assertEquals((0 until 4).map(i => m.read(0xc0ff00+i*2)).toList,List(77,80,0,0x1a))
      command(0xff)
      program(0xc11234,0x38)
      assertEquals(m.read(0xc00000)&16,16)
      assert(!c.pack.get.dirty)
      command(0x50,0xff)
      m.write(0x0d5000,128)
      m.write(0x0e5000,128)
      program(0xc11234,0x38)
      program(0xc11234,0x0f)
      program(0xc21234,0x35)
      assertEquals(m.read(0xc00000),128)
      command(0xff)
      assertEquals(m.read(0xd11234),8)
      command(0x20)
      m.write(0xc20000,0xd0)
      command(0xff)
      assertEquals(m.read(0xc21234),255)
      assertEquals(m.read(0xc11234),8)
      assert(c.pack.get.dirty)
      c.save(dir)
      assert(!c.pack.get.dirty)
      assert(Files.readAllBytes(dir.resolve("game.bs")).sameElements(pack()))
      val again = Cartridge.pair(dir.resolve(BsMedia.file),dir.resolve("game.bs"),dir)
      again.restore(dir)
      assertEquals(new Machine(again).read(0xc11234),8)
      val other = pack()
      other(0) = 12
      val fresh = Cartridge.load(Files.write(dir.resolve("other.bs"),other),dir)
      fresh.restore(dir)
      assertEquals(new Machine(fresh).read(0xc11234),255)
      command(0xa7,0xd0,0x71)
      assertEquals(m.read(0xc00004),128)
      command(0xff)
      assert(c.pack.get.data.forall(_ == -1))
      Files.write(dir.resolve(again.pack.get.id+".bsflash"),Array[Byte](0))
      intercept[IllegalArgumentException](again.restore(dir))
    }
  }

  test("direct LoROM and HiROM entry and headerless pack in ZIP with a supplied BIOS") {
    temp { dir =>
      for hi <- Seq(false,true) do
        val b = pack(hi)
        val c = Cartridge.load(Files.write(dir.resolve("direct.bs"),new Array[Byte](512) ++ b),dir)
        assertEquals(c.title,"BS TEST")
        assertEquals(c.mapping,if hi then Mapping.HiROM else Mapping.LoROM)
        assert(!c.sa1 && !c.pal)
        val m = new Machine(c)
        m.frame(false)
        assert(m.cpu.stopped)
        assertEquals(m.read(0x135567),0x5a)
      val zip = dir.resolve("pack.zip")
      Using.resource(new ZipOutputStream(Files.newOutputStream(zip))) { out =>
        out.putNextEntry(new ZipEntry("data/PACK.BS"))
        out.write(new Array[Byte](0x20000))
      }
      intercept[BsMedia.MissingBios](Cartridge.load(zip,dir))
      Files.write(dir.resolve(BsMedia.file),new Array[Byte](0x100000))
      intercept[BsMedia.MissingBios](Cartridge.load(zip,dir))
      Files.write(dir.resolve(BsMedia.file),bios)
      assertEquals(Cartridge.load(zip,dir).pack.get.data.length,0x20000)
      intercept[IllegalArgumentException](new BsMemory(new Array[Byte](0x60000)))
    }
  }

  private def game(hi: Boolean,sa1: Boolean): Array[Byte] =
    val b = new Array[Byte](if hi then 0x100000 else 0x300000)
    val h = if hi then 0xffc0 else 0x7fc0
    "ZATJ".getBytes(StandardCharsets.US_ASCII).copyToArray(b,h-14)
    code(b,h+21,if sa1 then 0x23 else if hi then 0x21 else 0x20,if sa1 then 0x35 else 2,11,3,0,0x33)
    code(b,h+60,0x00,0x80)
    code(b,h & ~0x7fff,0x78,0xdb)
    b

  test("data packs use different LoROM and HiROM windows and retain the game's own SRAM") {
    temp { dir =>
      val data = pack()
      data(0x12345) = 0x3b
      val other = Files.write(dir.resolve("cart.bs"),data)
      for hi <- Seq(false,true) do
        val b = game(hi,false)
        if !hi then
          b(0x200234) = 81
          b(0x100234) = 73
        val base = Files.write(dir.resolve("base.sfc"),b)
        val cart = Cartridge.pair(base,other,dir)
        val m = new Machine(cart)
        val addr = if hi then 0xe12345 else 0xc22345
        assertEquals(m.read(addr),0x3b)
        if !hi then
          assertEquals(m.read(0xc2a345),0x3b)
          assertEquals(m.read(0x808234),81)
          assertEquals(m.read(0xa08234),73)
          assertEquals(m.read(0x208234),73)
        val ram = if hi then 0x206111 else 0x700111
        m.write(ram,0x4c)
        val command = if hi then 0xe00000 else 0xc00000
        m.write(command,0x10)
        m.write(addr,0x0f)
        m.write(command,255)
        assertEquals(m.read(addr),11)
        cart.save(dir)
        val standalone = Cartridge.load(base,dir)
        standalone.restore(dir)
        assertEquals(new Machine(standalone).read(ram),0x4c)
        val otherCart = Cartridge.pair(base,other,dir)
        otherCart.restore(dir)
        assertEquals(new Machine(otherCart).read(addr),11)
      val normal = game(false,false)
      normal(0x7fb2) = 0
      val file = Files.write(dir.resolve("normal.sfc"),normal)
      intercept[IllegalArgumentException](Cartridge.pair(file,other,dir))
    }
  }

  test("SA-1 bank selection exposes a pack to both CPUs without disturbing reset vectors") {
    temp { dir =>
      val base = Files.write(dir.resolve("base.sfc"),game(false,true))
      val data = pack()
      data(0x12345) = 0x43
      val cart = Cartridge.pair(base,Files.write(dir.resolve("game.bs"),data),dir)
      val m = new Machine(cart)
      val sa = m.expansion.asInstanceOf[Sa1]
      assertEquals(m.read(0xc12345),0)
      m.write(0x2220,4)
      assertEquals(m.read(0xc12345),0x43)
      assertEquals(sa.read(0xc12345),0x43)
      assertEquals(m.read(0x02a345),0)
      assertEquals(m.read(0xfffd),128)
      m.write(0x2220,0x84)
      assertEquals(m.read(0x02a345),0x43)
      assertEquals(sa.read(0x02a345),0x43)
      m.write(0x2220,0)
      assertEquals(m.read(0xc12345),0)
    }
  }

  test("receiver delivers two independent streams with separate data, status and summary reads") {
    temp { dir =>
      val now = Clock.fixed(Instant.parse("2000-02-29T14:23:45Z"),ZoneOffset.ofHours(9))
      val r = new BsReceiver(dir,now)
      r.write(0x2194,1)
      val frame = 21477272/600
      val first = Array.tabulate[Byte](47)(i => (20+i).toByte)
      Files.write(dir.resolve("BSX0124-0.bin"),first)
      Files.write(dir.resolve("BSX0124-1.bin"),Array[Byte](4,3,2,1))
      r.write(0x2188,0x24)
      r.write(0x2189,0xc1)
      assertEquals(r.read(0x2189),1)
      for p <- List(0x218b,0x218c,0x2191,0x2192) do r.write(p,1)
      assertEquals(r.read(0x218a),0)
      r.run(frame*2+1)
      assertEquals(r.read(0x2190),1)
      assertEquals(r.read(0x218a),3)
      assertEquals(r.read(0x218b),16)
      assertEquals(r.read(0x218a),2)
      assertEquals(r.read(0x218b),0)
      assertEquals(r.read(0x218b),128)
      assertEquals(r.read(0x218d),144)
      assertEquals(r.read(0x218d),0)
      assertEquals(r.read(0x2191),144)
      val date = Array.fill(22)(r.read(0x2192))
      assertEquals(date.slice(10,18).toList,List(45,23,23,3,29,2,208,7))
      val received = Array.fill(66)(r.read(0x218c))
      assertEquals(received.take(47).toList,first.map(_ & 255).toList)
      assert(received.drop(47).forall(_ == 0))
      r.run(21477272/20)
      assertEquals(r.read(0x218a),1)
      assertEquals(r.read(0x218b),144)
      assertEquals(r.read(0x218c),4)
      r.write(0x218c,0)
      r.run(21477272)
      assertEquals(r.read(0x218a),0)
      assertEquals(r.read(0x2190),1)
    }
  }

  test("receiver overrun can be cleared and a missing channel does not replay stale data") {
    temp { dir =>
      val r = new BsReceiver(dir)
      r.write(0x2194,1)
      Files.write(dir.resolve("BSX0001-0.bin"),Array.fill[Byte](22*129)(0x45))
      r.write(0x2188,1)
      r.write(0x218b,1)
      r.write(0x218c,1)
      r.run(21477272)
      assertEquals(r.read(0x218a),255)
      assertEquals(r.read(0x218d)&8,8)
      r.write(0x2188,2)
      r.write(0x218b,1)
      r.write(0x218c,1)
      r.run(21477272)
      assertEquals(r.read(0x218a),0)
      assertEquals(r.read(0x218c),0)
    }
  }

  test("the B-bus can DMA a broadcast frame to WRAM from a mirrored receiver port") {
    withPack { (dir,c) =>
      val folder = Files.createDirectory(dir.resolve("satellaview"))
      val body = Array.tabulate[Byte](22)(i => (i*13).toByte)
      Files.write(folder.resolve("BSX0121-0.bin"),body)
      val m = new Machine(c)
      m.write(0x802194,1)
      m.write(0x80218e,0x21)
      m.write(0x80218f,1)
      m.write(0x2191,1)
      m.write(0x2192,1)
      m.frame(false)
      assertEquals(m.read(0x2190),1)
      assertEquals(m.read(0x2191),144)
      Seq(128,0x92,0,4,0x7e,22,0).zipWithIndex.foreach((v,i) => m.write(0x4300+i,v))
      m.write(0x420b,1)
      assertEquals(m.wram.slice(1024,1046).toList,body.toList)
      assertEquals(m.read(0x2193),144)
      m.write(0x2194,255)
      assertEquals(m.read(0x2194),15)
      assertEquals(m.read(0x2196)&2,0)
    }
  }

  test("an ordinary cartridge can connect and disconnect the expansion receiver independently") {
    val bytes = game(false,false)
    bytes(0x7fb2) = 0
    val m = new Machine(Cartridge.parse(bytes))
    def port(): Int =
      m.write(0,0x53)
      m.read(0x2188)
    assertEquals(port(),0x53)
    m.connectReceiver(true)
    assertEquals(port(),0)
    m.write(0x2188,0xe6)
    assertEquals(port(),0xe6)
    m.connectReceiver(false)
    assertEquals(port(),0x53)
    m.connectReceiver(true)
    assertEquals(port(),0)
  }
