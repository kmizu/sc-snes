package scsnes

class AddressCyclesSuite extends munit.FunSuite:
  private class Trace(op: Int,operand: Int) extends Bus:
    val events = new StringBuilder
    val writes = scala.collection.mutable.ArrayBuffer.empty[Int]
    override def idle(): Unit = events.append('-')
    def read(addr: Int): Int =
      events.append('R')
      addr match
        case 0x8000 => op
        case 0x8001 => operand & 255
        case 0x8002 => operand >> 8
        case 0xffff => 0x34
        case 0 => 0x12
        case 0x10000 => 0x56
        case _ => 0
    def write(addr: Int,value: Int): Unit =
      events.append('W')
      writes += addr

  test("Index and direct-page penalties precede the effective bus access"):
    def check(op: Int,operand: Int,index: Int,dp: Int,expected: String,wide: Boolean = false): Unit =
      val t = new Trace(op,operand)
      val c = new Cpu(t)
      c.pc = 0x8000
      c.emulation = false
      c.p = if wide then 32 else 48
      c.x = index
      c.dp = dp
      val cycles = c.step()
      assertEquals(t.events.toString,expected,f"opcode $op%02x")
      assertEquals(cycles,expected.length)
    check(0xbd,254,1,0,"RRRR")
    check(0xbd,255,1,0,"RRR-R")
    check(0xbd,0,0,0,"RRR-R",true)
    check(0x9d,0,0,0,"RRR-W")
    check(0xb5,0,0,1,"RR--R")
    check(0x81,0,0,1,"RR--RRW")
    check(0xa3,0,0,0,"RR-R")
    check(0x93,0,0,0,"RR-RR-W")

  test("Direct and stack operands wrap at bank zero, absolute operands carry"):
    for (op,expected) <- Seq(0xa5 -> 0x1234,0xa3 -> 0x1234,0xad -> 0x5634,
                              0x85 -> 0,0x83 -> 0,0x8d -> 0x10000,0x06 -> 0,0x0e -> 0x10000) do
      val t = new Trace(op,65535)
      val c = new Cpu(t)
      c.pc = 0x8000
      c.emulation = false
      c.dp = 0xff00
      c.s = 0xff00
      c.p = 0
      c.step()
      if t.writes.isEmpty then assertEquals(c.a,expected)
      else assertEquals(t.writes.sorted.toList,List(65535,expected).sorted)
