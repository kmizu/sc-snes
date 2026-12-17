package scsnes

class InterruptSuite extends munit.FunSuite:
  private def timer(mode: Int,h: Int,v: Int): Interrupts =
    val t = new Interrupts
    t.begin(262*1364,225,false,false)
    t.setTimers(h,v)
    t.setMode(mode)
    t

  test("TIMEUP can't be cleared during the assertion pulse and doesn't repeat on the same line") {
    val t = timer(32,0,8)
    t.advance(8*1364+8)
    assert(!t.readIrq())
    t.advance(8*1364+10)
    assert(t.readIrq() && !t.irq)
    t.advance(8*1364+14)
    assert(t.irq && t.readIrq() && !t.readIrq())
    t.advance(8*1364+1300)
    assert(!t.irq)
  }

  test("mid-line HTIME writes replace a future comparison, disabling clears pending IRQ") {
    val t = timer(48,60,20)
    t.advance(20*1364+100)
    t.setTimers(100,20)
    t.advance(20*1364+256)
    assert(!t.readIrq())
    t.advance(20*1364+418)
    assert(t.irq)
    t.setMode(0)
    assert(!t.readIrq())
    t.setMode(32)
    t.advance(20*1364+426)
    assert(t.irq)
  }

  test("last H compare carries into next scanline, H=0 is earlier than H=1") {
    for (h,offset) <- List((339,1370),(0,10),(1,18)) do
      val t = timer(48,h,2)
      t.advance(2*1364+offset-2)
      assert(!t.readIrq())
      t.advance(2*1364+offset)
      assert(t.readIrq())
  }

  test("Moving vblank across the beam re-arms NMI without repeating on acknowledgement") {
    val t = timer(128,0,0)
    val at = 230*1364+100
    t.advance(at)
    assert(t.takeNmi() && t.readNmi())
    t.advance(at+4)
    assert(!t.readNmi() && !t.takeNmi())
    t.setVblank(240)
    t.advance(at+8)
    t.setVblank(225)
    t.advance(at+10)
    assert(t.readNmi() && !t.takeNmi())
    t.advance(at+14)
    assert(t.takeNmi())
    t.setVblank(240)
    t.advance(at+18)
    assert(!t.readNmi())
    t.advance(240*1364+6)
    assert(t.takeNmi() && t.readNmi())
  }

  test("NMI edge survives RDNMI acknowledgement and re-enabling uses the line level") {
    val t = timer(128,0,0)
    val start = 225*1364
    t.advance(start+2)
    assert(t.readNmi() && !t.takeNmi())
    t.advance(start+6)
    assert(t.readNmi() && !t.readNmi())
    assert(t.takeNmi() && !t.takeNmi())
    t.setMode(0)
    t.setMode(128)
    assert(!t.takeNmi())
    val delayed = timer(0,0,0)
    delayed.advance(start+20)
    assert(!delayed.takeNmi())
    delayed.setMode(128)
    assert(delayed.takeNmi())
    delayed.setMode(0)
    delayed.setMode(128)
    assert(delayed.takeNmi())
  }
