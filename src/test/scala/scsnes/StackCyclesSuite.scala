package scsnes

class StackCyclesSuite extends munit.FunSuite:
  private class Trace extends Bus:
    val events = new StringBuilder
    val ram = new Array[Int](65536)
    override def idle(): Unit = events.append('-')
    def read(addr: Int): Int =
      events.append('R')
      ram(addr & 65535)
    def write(addr: Int,value: Int): Unit =
      events.append('W')
      ram(addr & 65535) = value

  test("WDM skips its signature without reading the next bank or a device register"):
    val t = new Trace
    val c = new Cpu(t)
    c.pc = 0xffff
    c.pb = 0x410000
    t.ram(c.pc) = 0x42
    assertEquals(c.step(),2)
    assertEquals(t.events.toString,"R-")
    assertEquals(c.pc,1)
    assertEquals(c.pb,0x410000)

  test("Unaligned (dp,X) wraps the pointer high byte only in emulation mode"):
    for emu <- Seq(false,true) do
      val t = new Trace
      val c = new Cpu(t)
      c.emulation = emu
      c.dp = 0x1234
      c.x = 1
      t.ram(0) = 0xa1
      t.ram(1) = 0xca
      t.ram(0x12ff) = 0x56
      t.ram(0x1200) = 0x21
      t.ram(0x1300) = 0x43
      t.ram(0x2156) = 0x67
      t.ram(0x4356) = 0x89
      assertEquals(c.step(),7)
      assertEquals(c.a,if emu then 0x67 else 0x89)

  test("Stack bus phase for push, pull, PER and returns at both widths"):
    for narrow <- Seq(true,false) do
      def check(op: Int,expected: String): Unit =
        val t = new Trace
        val c = new Cpu(t)
        c.emulation = narrow
        c.p = if narrow then 0x34 else 0
        t.ram(0) = op
        val cycles = c.step()
        assertEquals(t.events.toString,expected,f"opcode $op%02x")
        assertEquals(cycles,expected.length,f"opcode $op%02x")
      for op <- Seq(8,0x4b,0x8b) do check(op,"R-W")
      for op <- Seq(0x48,0x5a,0xda) do check(op,if narrow then "R-W" else "R-WW")
      for op <- Seq(0x68,0x7a,0xfa) do check(op,if narrow then "R--R" else "R--RR")
      check(0x0b,"R-WW")
      check(0x2b,"R--RR")
      check(0x28,"R--R")
      check(0xab,"R--R")
      check(0x60,"R--RR-")
      check(0x6b,"R--RRR")
      check(0x62,"RRR-WW")
      check(0x20,"RRR-WW")
      check(0x22,"RRRW-RWW")
      check(0xfc,"RRWWR-RR")
      check(0x7c,"RRR-RR")

  test("JSL and indexed JSR fetch the last operand after overlapping stack writes"):
    for op <- Seq(0x22,0xfc) do
      val t = new Trace
      val c = new Cpu(t)
      c.pc = 0x1f0
      c.s = if op == 0x22 then 0x1f3 else 0x1f2
      t.ram(0x1f0) = op
      t.ram(0x1f1) = 0x34
      t.ram(0x1f2) = 0x12
      t.ram(0x1f3) = 0x81
      t.ram(0x134) = 0x56
      t.ram(0x135) = 0x78
      c.step()
      assertEquals(c.pb | c.pc,if op == 0x22 then 0x1234 else 0x7856)
      assertEquals(c.s,0x1f0)

  test("NMI and RTI preserve PC, native bank and decimal flag with correct bus order"):
    for narrow <- Seq(true,false) do
      val t = new Trace
      val c = new Cpu(t)
      c.emulation = narrow
      c.pc = 0x8345
      c.pb = if narrow then 0 else 0x820000
      c.p = if narrow then 0x38 else 8
      c.nmi = true
      t.ram(if narrow then 0xfffb else 0xffeb) = 0x91
      t.ram(0x9100) = 0x40
      assertEquals(c.step(),if narrow then 7 else 8)
      assertEquals(t.events.toString,if narrow then "R-WWWRR" else "R-WWWWRR")
      assertEquals(c.p & 12,4)
      t.events.clear()
      assertEquals(c.step(),if narrow then 6 else 7)
      assertEquals(t.events.toString,if narrow then "R--RRR" else "R--RRRR")
      assertEquals(c.pb | c.pc,if narrow then 0x8345 else 0x828345)
      assertEquals(c.p,if narrow then 0x38 else 8)
      assertEquals(c.s,0x1ff)
