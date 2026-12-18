package scsnes

class EnvelopeSuite extends munit.FunSuite:
  test("ENDX writes immediately clear visible and pending flags at every DSP phase") {
    for phase <- 0 until 32 do
      val ram = new Array[Int](65536)
      ram(0x101) = 2
      ram(0x103) = 2
      ram(0x200) = 3
      val d = new Dsp(ram)
      d.write(0x5d,1)
      d.write(0x6c,0x20)
      d.write(3,0x10)
      d.write(0x4c,1)
      d.advance(16*32+phase)
      assertEquals(d.reg(0x7c),1)
      d.write(0x7c,0xa5)
      for delta <- 0 until 32 do
        assertEquals(d.reg(0x7c),0,s"phase=$phase delta=$delta")
        d.advance(1)
  }

  test("Looping BRR voices accumulate ENDX flags after a write without recycling the CPU byte") {
    val ram = new Array[Int](65536)
    ram(0x101) = 2
    ram(0x103) = 2
    ram(0x200) = 3 // one silent block, END + LOOP
    val d = new Dsp(ram)
    d.write(0x5d,1)
    d.write(0x6c,0x20)
    for n <- 0 until 8 do d.write(16*n+3,0x10)
    d.write(0x4c,255)
    d.advance(16*32)
    assertEquals(d.reg(0x7c),255)
    d.write(0x7c,0xaa)
    d.advance(3)
    assertEquals(d.reg(0x7c),0)
    var flags = 0
    for _ <- 0 until 16*32 do
      d.advance(1)
      val next = d.reg(0x7c)
      if next != flags then
        assertEquals(next,2*flags+1)
        flags = next
    assertEquals(flags,255)
  }

  test("SPC700 reads ENDX through DSPDATA across the echo gap, including address mirrors") {
    val s = new Spc()
    s.pc = 0x200
    Seq(0x8f,0x7c,0xf2,0x8f,0x5a,0xf3,0xe4,0xf3,0x8f,0xfc,0xf2,0xe4,0xf3,0xe4,0xf3)
      .zipWithIndex.foreach((op,i) => s.ram(s.pc+i) = op)
    s.dsp.advance(14)
    assertEquals(s.step(),5)
    assertEquals(s.step(),5) // write after phase 23
    assertEquals(s.step(),3)
    assertEquals(s.a,0)
    s.step()
    s.step() // phase 2 of next sample has published the cleared flags
    assertEquals(s.a,0)
    s.step()
    assertEquals(s.a,0)
  }

  private def synth(gain: Int): Dsp =
    val d = new Dsp(new Array[Int](65536))
    d.write(0x6c,0x20)
    for n <- 0 until 8 do d.write(16*n+7,gain)
    d.write(0x4c,255)
    d

  test("All eight ENVX registers publish key-on levels three clocks apart") {
    val d = synth(0)
    for n <- 0 until 8 do d.write(16*n+7,20+n)
    d.advance(7*32)
    for phase <- 0 until 32 do
      d.advance(1)
      for n <- 0 until 8 do
        assertEquals(d.reg(16*n+8),if phase >= 4+3*n then 20+n else 0,s"voice=$n phase=$phase")
  }

  test("OUTX and ENVX writes can replace the shared pending value for a different voice") {
    for n <- 0 until 8; offset <- Seq(8,9); distance <- 0 to 3 do
      val d = new Dsp(new Array[Int](65536))
      val publish = n*3 + (if offset == 8 then 4 else 3)
      val source = ((n+1)%8)*16+offset
      val target = n*16+offset
      d.advance(publish-distance)
      d.write(source,0x5a)
      d.advance(distance)
      assertEquals(d.reg(target),0)
      d.advance(1)
      // The internal sample is captured two clocks before publication.
      assertEquals(d.reg(target),if distance < 2 then 0x5a else 0,
        s"voice=$n offset=$offset distance=$distance")
      d.advance(32)
      assertEquals(d.reg(target),0)
  }

  test("GAIN linear and exponential decrease, linear and bent increase, clipping and hold") {
    val d = synth(96)
    // Switch after voice 7 has generated and before voice 0 starts again.
    d.advance(8*32+21)
    val settings = Seq(0x9f,0xbf,0xdf,0xff,0x80,0xa0,0xc0,0xe0)
    for n <- settings.indices do d.write(16*n+7,settings(n))
    d.advance(11+32)
    var exponential = 1536
    for step <- 1 to 80 do
      d.sample()
      exponential = exponential*255/256
      val expected = Seq((96-2*step).max(0),exponential/16,(96+2*step).min(127),
        (96+step/2).min(127),96,96,96,96)
      assertEquals(settings.indices.map(n => d.reg(16*n+8)),expected,s"step=$step")
  }

  test("ADSR crosses attack, decay and sustain before key-off drains to silence") {
    val d = synth(0)
    d.write(5,0xff) // attack in two steps, decay every other sample
    d.write(6,0xc0) // sustain below 7/8 of peak, no further decay
    for k <- 0 to 310 do
      if k == 82 then d.write(0x5c,1)
      d.sample()
      // ENVX publishes the high seven bits two samples after the envelope step.
      val step = k-2
      val level =
        if step < 5 then 0
        else if step == 5 then 1024
        else if step < 69 then 2047-8*((step-6)/2)
        // At step 69 the proposed 1791 triggers sustain on a non-tick.
        // The last committed level (1799) remains until release.
        else if step < 82 then 1799
        else (1799-8*(step-81)).max(0)
      assertEquals(d.reg(8),level >> 4,s"sample=$k")
  }

  test("All 31 active GAIN rates follow the shared counter across its wrap") {
    val periods = Seq(2048,1536,1280,1024,768,640,512,384,320,256,192,160,128,96,80,
      64,48,40,32,24,20,16,12,10,8,6,5,4,3,2,1)
    val d = synth(0)
    var sample = 0
    def next(): Unit =
      d.samples = 0
      d.sample()
      sample += 1
    for _ <- 0 until 30700 do next()
    for rate <- 1 to 31 do
      d.write(7,0)
      for _ <- 1 to 3 do next()
      d.write(7,0xc0+rate)
      val period = periods(rate-1)
      val origin = Seq(0,1040,536)((rate-1)%3)
      val wait = Math.floorMod(origin-sample,period)
      for _ <- 0 until wait+2 do
        next()
        assertEquals(d.reg(8),0,s"rate=$rate sample=$sample")
      next()
      assertEquals(d.reg(8),2,s"rate=$rate sample=$sample")
  }
