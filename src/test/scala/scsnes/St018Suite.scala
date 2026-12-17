package scsnes

import java.nio.file.{Files,Path}
import java.nio.{ByteBuffer,ByteOrder}
import java.security.MessageDigest

class St018Suite extends munit.FunSuite:
  private class Core(program: Int*) extends ArmV3:
    val words = new Array[Int](4096+2) // two lookahead fetches
    program.copyToArray(words)
    protected def load(a: Int,byte: Boolean): Int =
      val w = words(a >>> 2)
      if byte then (w >>> (8*(a & 3)))&255 else w
    protected def store(a: Int,value: Int,byte: Boolean): Unit =
      val i = a >>> 2
      val shift = (a & 3)*8
      words(i) = if !byte then value else (words(i) & ~(255<<shift)) | ((value&255)<<shift)
    def run(n: Int): Unit = for _ <- 0 until n do stepArm()

  test("ARM data processing, shifter carry and condition flags match 4096 independent instruction traces") {
    var seed = 0x7358
    val ops = Array.tabulate(4096) { i =>
      seed = seed*1664525+1013904223
      val cond = if i%3 == 1 then (seed >>> 28)%15 else 14
      val code = (seed >>> 19)&15
      val test = code >= 8 && code <= 11
      val rn = if code == 13 || code == 15 then 0 else (seed >>> 16)&7
      val rd = if test then 0 else (seed >>> 12)&7
      val flags = if test then 1 else (seed >>> 11)&1
      val operand = i%3 match
        case 0 => 0x2000000 | (seed&4095)
        case 1 => seed & 0xfe7
        case 2 => (seed & 0x767) | 16
      (cond<<28) | (code<<21) | (flags<<20) | (rn<<16) | (rd<<12) | operand
    }
    val core = new Core(ops*)
    val digest = MessageDigest.getInstance("SHA-256")
    val step = ByteBuffer.allocate(36).order(ByteOrder.LITTLE_ENDIAN)
    for _ <- ops do
      core.stepArm()
      step.clear()
      for i <- 0 until 8 do step.putInt(core.register(i))
      step.putInt(core.statusWord & 0xf0000000)
      digest.update(step.array())
    // Unicorn 2.1.4 (ARM mode) ran this same program offline.
    assertEquals(java.util.HexFormat.of.formatHex(digest.digest()),
      "68c189880197df3bedcea21515882f98c45ce453048ff5cd3ff83f8fe56e32e8")
  }

  test("ARM multiply, MLA, BL and STMDB/LDMIA return through a saved PC") {
    val core = new Core(
      0xe3a0dc02, // mov sp,#512
      0xe3a00006,0xe3a01007, // r0=6, r1=7
      0xeb000001, // bl 24
      0xe3a05055,0xeafffffe,
      0xe92d4003, // stmdb sp!,{r0,r1,lr}
      0xe0020190, // mul r2,r0,r1
      0xe0232190, // mla r3,r0,r1,r2
      0xe3a00000,0xe3a01000,
      0xe8bd8003) // ldmia sp!,{r0,r1,pc}
    core.run(11)
    assertEquals((0 to 5).map(core.register),Seq(6,7,42,84,0,85))
    assertEquals(core.register(13),512)
    assertEquals(core.words(127),16)
  }

  test("26-bit R15 distinguishes address operands, packed status, BL and MOVS return") {
    val c = new Core(0xe321f0c3,0xe1a0000f,0xe28f1000,0xeb000000,0xe3a02055,0xe1b0f00e)
    c.run(4)
    assertEquals(c.register(0),0x0c00000f)
    assertEquals(c.register(1),16)
    assertEquals(c.register(14),0x0c000013)
    c.run(2)
    assertEquals(c.register(2),85)
    assertEquals(c.statusWord,0xc3)
  }

  test("TEQP changes 26-bit banks but user mode may only change flags") {
    val c = new Core(0xe3a0d077,0xe321f003,0xe33ff002,0xe3a0d044,0xe33ff003,
      0xe33ff000,0xe33ff103)
    c.run(3)
    assertEquals(c.statusWord,2)
    c.run(2)
    assertEquals(c.register(13),0x77)
    c.run(2)
    assertEquals(c.statusWord,0xc0000000)
  }

  test("26-bit SWI uses a 32-bit handler and restores the original status") {
    val c = new Core(0xea000002,0,0xe14f2000,0xe1b0f00e,0xe321f0c0,0xef000000,0xe1a0000f)
    c.run(3)
    assertEquals(c.statusWord,0xd3)
    assertEquals(c.register(14),24)
    c.run(3)
    assertEquals(c.register(2),0xc0)
    assertEquals(c.register(0),0x0c000020)
  }

  test("26-bit STM packs status and LDM with caret restores it from the same transfer") {
    val c = new Core(0xe321f0c3,0xe3a01080,0xe8818000,0xe33ff002,0xe8d18000,0xe3a02044)
    c.run(3)
    assertEquals(c.words(32),0x0c000017)
    c.run(1)
    assertEquals(c.statusWord,2)
    c.run(1)
    assertEquals(c.statusWord,0xc3)
    assertEquals(c.register(15),20)
    c.run(1)
    assertEquals(c.register(2),68)
  }

  test("26-bit IRQ saves a plain address and returns to packed user state") {
    val c = new Core(0xe321f040,0xe1a0000f,0,0,0,0,0xe25ef004)
    c.run(1)
    c.irqLine = true
    c.run(1)
    assertEquals(c.register(14),8)
    assertEquals(c.statusWord,0xd2)
    c.irqLine = false
    c.run(2)
    assertEquals(c.register(0),0x0400000c)
    assertEquals(c.statusWord,0x40)
  }

  test("26-bit vector writes abort before changing the vector table") {
    val c = new Core(0xe321f003,0xe5800008,0x11223344)
    c.run(2)
    assertEquals(c.words(2),0x11223344)
    assertEquals(c.statusWord,0x97)
    assertEquals(c.register(14),12)
    assertEquals(c.register(15),16)
  }

  test("FIQ preempts IRQ, banks r8, and both return to the interrupted instruction") {
    val c = new Core(0xe3a08017,0xe321f013,0xe3a00042,0xeafffffe,0,0,
      0xe25ef004,0xe3a08055,0xe25ef004)
    c.irqLine = true
    c.fiqLine = true
    c.run(2)
    assertEquals(c.register(15),8)
    c.run(1)
    assertEquals(c.statusWord,0xd1)
    assertEquals(c.register(15),28)
    assertEquals(c.register(14),12)
    c.fiqLine = false
    c.run(1)
    assertEquals(c.register(8),85)
    c.run(1)
    assertEquals(c.register(8),23)
    assertEquals(c.statusWord,0x13)
    c.run(1)
    assertEquals(c.statusWord,0x92)
    assertEquals(c.register(15),24)
    assertEquals(c.register(14),12)
    c.irqLine = false
    c.run(2)
    assertEquals(c.statusWord,0x13)
    assertEquals(c.register(0),66)
  }

  test("ARM stores cannot replace prefetched instructions until a branch refills the pipeline") {
    val c = new Core(0xe59f000c,0xe58f0000,0xe1a00000,0xe3a01001,0xeafffffd,0xe3a01002)
    c.run(4)
    assertEquals(c.words(3),0xe3a01002)
    assertEquals(c.register(1),1)
    c.run(2)
    assertEquals(c.register(1),2)
  }

  test("ARM unaligned LDR rotates, STR aligns and SWPB exchanges only the selected byte") {
    val core = new Core(0xe3a01c01,0xe5912001,0xe5812006,0xe3a000ab,0xe2811002,0xe1413090)
    core.words(64) = 0x12345678
    core.run(6)
    assertEquals(core.register(2),0x78123456)
    assertEquals(core.words(65),0x78123456)
    assertEquals(core.register(3),0x34)
    assertEquals(core.words(64),0x12ab5678)
  }

  test("MSR, MRS, banked stack pointers, SWI and MOVS PC restore the caller mode") {
    val core = new Core(0xea000002,0,0xe14f2000,0xe1b0f00e, // handler MRS r2,SPSR and return
      0xe3a0d030,0xe321f0d2,0xe3a0d040,0xef000000,0xe10f3000)
    core.run(5)
    assertEquals(core.register(15),8)
    assertEquals(core.register(13),48)
    assertEquals(core.register(14),32)
    core.run(3)
    assertEquals(core.register(2),0xd2)
    assertEquals(core.register(3),0xd2)
    assertEquals(core.register(13),64)
  }

  private def usingBoard(split: Boolean)(f: Machine => Unit): Unit =
    val dir = Files.createTempDirectory("st018")
    val host = new Array[Byte](0x80000)
    Array(0xad,4,0x38,0x10,0xfb, // poll reset
      0xa9,42,0x8d,2,0x38, // send 42
      0xad,4,0x38,0x29,1,0xf0,0xf9, // wait for reply
      0xad,0,0x38,0x8d,0,1,0xdb).map(_.toByte).copyToArray(host)
    host(0x7fd5) = 0x30
    host(0x7fd6) = 0xf5.toByte
    host(0x7fd7) = 9
    host(0x7fd8) = 3
    host(0x7ffd) = 0x80.toByte
    val file = dir.resolve("arm.sfc")
    try
      Files.write(file,host)
      val missing = Cartridge.load(file,dir)
      assert(missing.st018 && !missing.supported)
      val image = new Array[Byte](0x28000)
      ByteBuffer.wrap(image).order(ByteOrder.LITTLE_ENDIAN).asIntBuffer().put(Array(
        0xe3a01101, // r1 = 0x40000000
        0xe5d12020,0xe3120008,0x0afffffc, // poll incoming
        0xe5d13010,0xe3a0420a,0xe5d45003, // r3 = latch, r5 = data ROM[3]
        0xe0833005,0xe3a0620e,0xe5863002,0xe5967000, // add, store and load internal work RAM
        0xe5c17000,0xe5c17010,0xeafffff2)) // send, signal, poll again
      image(0x20003) = 27
      if split then
        Files.write(dir.resolve("st018.program.rom"),image.take(0x20000))
        Files.write(dir.resolve("st018.data.rom"),image.drop(0x20000))
      else Files.write(dir.resolve("st018.rom"),image)
      val cart = Cartridge.load(file,dir)
      assert(cart.supported && cart.battery)
      f(new Machine(cart))
    finally
      val entries = Files.list(dir)
      try entries.forEach(p => Files.delete(p))
      finally entries.close()
      Files.delete(dir)

  test("65C816 polls the ST018 and exchanges a byte with synthetic ARM firmware in both formats") {
    for split <- Seq(false,true) do usingBoard(split) { m =>
      m.frame()
      assert(m.cpu.stopped)
      assertEquals(m.wram(0x100)&255,69)
      assertEquals(m.read(0xbf38fd),0x84)
      assertEquals(m.read(0x803802),0)
      assertEquals(m.read(0x003804),0x80)
      m.write(0x700055,0x6a)
      assertEquals(m.read(0xf00055),0x6a)
    }
  }

  test("ST018 unmapped reads expose the actual fetch from internal RAM") {
    usingBoard(false) { m =>
      val image = new Array[Byte](0x28000)
      ByteBuffer.wrap(image).order(ByteOrder.LITTLE_ENDIAN).asIntBuffer().put(Array(
        0xe3a00202,0xe3a0120e,0xe28f2008, // unmapped address, RAM base, payload
        0xe8920038,0xe8810038,0xe1a0f001, // copy three words and execute from RAM
        0xe5906000,0xeafffffe,0x12345678))
      val arm = new St018(m.cart,image)
      arm.run(66000)
      assertEquals(arm.register(6),0x12345678)
    }
  }

  test("ST018 timer commits all three bytes, counts elapsed cycles and stops at zero") {
    usingBoard(false) { m =>
      val image = new Array[Byte](0x28000)
      ByteBuffer.wrap(image).order(ByteOrder.LITTLE_ENDIAN).asIntBuffer().put(Array(
        0xe3a01101,0xe3a00005,0xe5c10020,0xe3a00002,0xe5c10024,
        0xe3a00001,0xe5c10028,0xe5c1002c,0xeafffffe))
      val arm = new St018(m.cart,image)
      var last = 0
      def advanceTo(cycles: Int): Unit =
        val master = (((65536L+cycles)*21477272+21439999)/21440000).toInt
        arm.run(master-last)
        last = master
      advanceTo(11)
      assertEquals(arm.timerCount,0)
      advanceTo(12)
      assertEquals(arm.timerCount,0x10205)
      advanceTo(13)
      assertEquals(arm.timerCount,0x10204)
      advanceTo(12+0x10204)
      assertEquals(arm.timerCount,1)
      advanceTo(12+0x10205)
      assertEquals(arm.timerCount,0)
      advanceTo(12+0x10209)
      assertEquals(arm.timerCount,0)
    }
  }

  test("ST018 reset holds the core, clears flags and restarts the ready delay") {
    usingBoard(false) { m =>
      val arm = m.expansion
      m.write(0x8038fc,1)
      arm.run(100000)
      assertEquals(m.read(0x3804),0)
      m.write(0x3804,0)
      arm.run(60000)
      assertEquals(m.read(0x3804),0)
      arm.run(6000)
      assertEquals(m.read(0x3804),128)
      m.write(0x3803,8)
      arm.run(1000)
      assertEquals(m.read(0x3804),133)
      assertEquals(m.read(0x3801),35)
      assertEquals(m.read(0x3801),0)
      m.write(0x3804,1)
      assertEquals(m.read(0x3804),0)
    }
  }
