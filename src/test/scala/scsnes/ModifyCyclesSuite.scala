package scsnes

class ModifyCyclesSuite extends munit.FunSuite:
  test("Read-modify-write instructions read low first, idle and write high first"):
    val ops = Seq(4,12,20,28) ++ (for base <- Seq(0,32,64,96,192,224); mode <- Seq(6,14,22,30) yield base+mode)
    for op <- ops; wide <- Seq(false,true) do
      val direct = (op & 8) == 0
      val indexed = (op & 0x12) == 0x12
      val events = new StringBuilder
      val c = new Cpu(new Bus:
        def read(addr: Int): Int = addr match
          case 0x8000 => op
          case 0x8001 => 0x42
          case 0x8002 => 0
          case 0x42 => events.append('l'); 0x55
          case 0x43 => events.append('h'); 0xaa
        override def idle(): Unit = events.append('-')
        def write(addr: Int,value: Int): Unit =
          assert(addr == 0x42 || addr == 0x43)
          events.append(if addr == 0x42 then 'L' else 'H')
          if op == 0x0c then assertEquals(value,if addr == 0x42 then 0x5f else 0xfa)
          if op == 0x1c then assertEquals(value,if addr == 0x42 then 0x50 else 0x0a)
      )
      c.pc = 0x8000
      c.emulation = false
      c.p = if wide then 0 else 0x30
      c.a = 0xf00f
      val cycles = c.step()
      val expected = (if indexed then "-" else "") + (if wide then "lh-HL" else "l-L")
      assertEquals(events.toString,expected,f"opcode $op%02x")
      assertEquals(cycles,expected.length+(if direct then 2 else 3),f"opcode $op%02x")
