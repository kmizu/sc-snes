package scsnes

import java.nio.file.{Files,Path}

class NecSuite extends munit.FunSuite:
  import NecBoard.*

  private def image(board: NecBoard): Array[Byte] =
    val b = new Array[Byte](if board == St010 then 0x100000 else 0x80000)
    b(0) = 0x78
    b(1) = 0xdb.toByte
    b(0x7ffd) = 0x80.toByte
    b(0x7fd5) = (if board == Dsp3 || board == Dsp4 then 0x30 else 0x20).toByte
    b(0x7fd6) = (if board.seta then 0xf6 else if board == Dsp1 || board == Dsp4 then 3 else 5).toByte
    b(0x7fda) = (if board == Dsp3 then 0xb2 else 1).toByte
    b(0x7fd7) = (if board == St010 then 10 else 9).toByte
    b

  private def ld(dest: Int,value: Int): Int = 0xc00000 | ((value & 65535) << 6) | dest
  private def jp(cond: Int,addr: Int): Int =
    0x800000 | (cond << 13) | ((addr & 2047) << 2) | ((addr >>> 11) & 3)
  private def words(b: Array[Byte],start: Int,program: Int*): Unit =
    for (op,i) <- program.zipWithIndex; byte <- 0 to 2 do
      b(3*(start+i)+byte) = (op >>> (8*byte)).toByte

  private def usingCart(kind: NecBoard,firmware: Array[Byte],split: Boolean = false)(f: (Machine,Path) => Unit): Unit =
    val dir = Files.createTempDirectory("scsnes-nec")
    val rom = dir.resolve("synthetic.sfc")
    try
      Files.write(rom,image(kind))
      val plain = Cartridge.load(rom,dir)
      assertEquals(plain.necBoard,Some(kind))
      assertEquals(plain.supported,kind == Dsp1 || kind == Dsp2)
      if split then
        Files.write(dir.resolve(kind.file+".program.rom"),firmware.take(3*kind.instructions))
        Files.write(dir.resolve(kind.file+".data.rom"),firmware.drop(3*kind.instructions))
      else Files.write(dir.resolve(kind.file+".rom"),firmware)
      val c = Cartridge.load(rom,dir)
      assert(c.supported && c.necFirmware.nonEmpty)
      val m = new Machine(c)
      assert(m.expansion.isInstanceOf[NecDsp])
      f(m,dir)
    finally
      val files = Files.list(dir)
      try files.forEach(p => Files.delete(p))
      finally files.close()
      Files.delete(dir)

  for board <- NecBoard.values do
    test(s"${board.file} request pin, 16-bit handshake and echo through a synthetic DSP program") {
      val code = new Array[Byte](board.size)
      words(code,0,
        ld(6,0),jp(0xbe,1), // request a word, wait for both bytes
        0x91,0x090000,0x16, // A = DR without request, increment A, return A
        jp(0xbe,5),jp(0x100,0))
      usingCart(board,code,board == Dsp3 || board == St010) { (m,_) =>
        val port = if board.seta then 0x600000 else if board == Dsp4 then 0x308000 else 0x208000
        val status = port+(if board.seta then 1 else 0x4000)
        m.expansion.run(40)
        assertEquals(m.read(status),0x80)
        m.write(port,255)
        assertEquals(m.read(status),0x90)
        m.write(port,0x34)
        m.expansion.run(60)
        assertEquals(m.read(status),0x80)
        assertEquals(m.read(port),0)
        assertEquals(m.read(status),0x90)
        assertEquals(m.read(port),0x35)
      }
    }

  test("NEC DSP instruction packing and data ROM word endianness") {
    for step <- List(3,4) do
      val b = new Array[Byte](2048*step+2048)
      b(0) = 0x97.toByte; b(1) = 0xc0.toByte
      b(2048*step) = 0x12; b(2048*step+1) = 0x34
      val fw = new NecFirmware(Dsp1,b)
      assertEquals(fw.program(0),jp(0xbe,0))
      assertEquals(fw.data(0),0x1234)
    intercept[IllegalArgumentException](new NecFirmware(St011,new Array[Byte](8192)))
    intercept[IllegalArgumentException](usingCart(Dsp3,new Array[Byte](8193))((_,_) => ()))
  }

  test("uPD96050 high-bank call/return, shared battery RAM, data ROM and page wrap") {
    val b = new Array[Byte](St010.size)
    words(b,0,ld(4,0x70f),jp(0x141,0x2800),ld(15,0x1234),jp(0x100,3))
    words(b,0x2800,ld(5,0x7ff),0x206f,0x400000) // copy ROM[RP] to RAM[DP], increment low nibble, return
    b(b.length-2) = 0x6a
    b(b.length-1) = 0x51
    usingCart(St010,b) { (m,dir) =>
      m.expansion.run(100)
      assertEquals(m.read(0x680e1e),0x6a)
      assertEquals(m.read(0xe80e1f),0x51)
      assertEquals(m.read(0x680e00),0x34)
      m.write(0x680e01,0x56)
      m.write(0x680e10,0x78)
      m.cart.save(dir)
      val restored = Cartridge.load(dir.resolve("synthetic.sfc"),dir)
      restored.restore(dir)
      assertEquals(restored.ram(0xe01) & 255,0x56)
      val boot = new Machine(restored)
      boot.expansion.run(100)
      // Initialization writes $1234 at word $700. Untouched SRAM must survive boot.
      assertEquals(boot.read(0x680e01),0x12)
      assertEquals(boot.read(0x680e10),0x78)
    }
  }

  test("NEC DSP signed multiply, cross-accumulator carry, overflow sign and 8-bit output") {
    val b = new Array[Byte](St011.size)
    words(b,0,
      ld(10,-2),ld(13,3),ld(1,0),
      0x210000,0x201f,             // OR high product into A and store
      ld(1,0),0x310000,0x201f,     // OR low product into A and store
      ld(1,65535),0x090000,        // INC A sets carry
      ld(2,4),ld(3,2),0x178030,0x202f, // ADC B,TR
      ld(1,0x7fff),0x090000,jp(0x92,19),
      ld(15,0xdead),jp(0x100,18),
      0x207f,ld(7,0x400),ld(6,0x37),jp(0xbe,22),jp(0x100,23))
    usingCart(St011,b) { (m,_) =>
      m.expansion.run(300)
      def word(i: Int) = m.read(0x680000+i*2) | (m.read(0x680001+i*2) << 8)
      assertEquals(word(0),65535)
      assertEquals(word(1),65524)
      assertEquals(word(2),7)
      assertEquals(word(3),0x7fff)
      assertEquals(m.read(0x600001),0x84)
      assertEquals(m.read(0x600000),0x37)
      assertEquals(m.read(0x600001),4)
    }
  }

  test("uPD77C25 and 65C816 exchange two bytes through a status-polling program") {
    val b = new Array[Byte](Dsp4.size)
    words(b,0,ld(6,0),jp(0xbe,1),0x91,0x0f0000,0x16,jp(0xbe,5),jp(0x100,0))
    usingCart(Dsp4,b) { (m,_) =>
      val code = Seq(
        0xaf,0,0xc0,0x30,0x10,0xfa, // wait for request
        0xa9,0x34,0x8f,0,0x80,0x30,
        0xa9,0x12,0x8f,0,0x80,0x30,
        0xaf,0,0xc0,0x30,0x10,0xfa, // wait for reply
        0xaf,0,0x80,0x30,0x85,0x40,
        0xaf,0,0x80,0x30,0x85,0x41,0xdb)
      code.zipWithIndex.foreach((v,i) => m.write(0x200+i,v))
      m.cpu.pc = 0x200
      m.frame(false)
      assert(m.cpu.stopped)
      assertEquals(m.read(0x40),0x12)
      assertEquals(m.read(0x41),0x34)
    }
  }

  test("uPD96050 ALU operations on boundary values stored through the parallel data bus") {
    val b = new Array[Byte](St011.size)
    val values = List(0,1,0x7fff,0x8000,0x8001,0xffff)
    val vectors = for x <- values; y <- values; op <- 1 to 15 yield (x,y,op)
    for ((x,y,op),i) <- vectors.zipWithIndex do
      words(b,6*i,ld(1,x),ld(3,y),ld(4,i),0x100030 | (op << 16),0x1f,0)
    val end = vectors.size*6
    words(b,end,jp(0x100,end))
    usingCart(St011,b) { (m,_) =>
      m.expansion.run(8000)
      for ((x,y,op),i) <- vectors.zipWithIndex do
        val expected = op match
          case 1 => x | y
          case 2 => x & y
          case 3 => x ^ y
          case 4 | 6 => x-y
          case 5 | 7 => x+y
          case 8 => x-1
          case 9 => x+1
          case 10 => ~x
          case 11 => x.toShort.toInt >> 1
          case 12 => 2*x
          case 13 => x*4+3
          case 14 => x*16+15
          case _ => ((x & 255)*256)+(x/256)
        val addr = 0x680000 + 2*i
        assertEquals(m.read(addr) | (m.read(addr+1) << 8),expected & 65535,s"op=$op x=$x y=$y")
    }
  }
