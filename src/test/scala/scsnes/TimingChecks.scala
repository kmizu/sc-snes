package scsnes

import java.nio.file.Path

/** The timing diagnostics finish by displaying blue and either stopping
  * the CPU or entering a final BRA loop. Check the exit path as well as
  * the picture, so a transient color cannot pass a hung test.
  */
object TimingChecks:
  def main(args: Array[String]): Unit =
    val tsc = new Machine(Cartridge.load(Path.of("target/rom-tests/timing/snes_test_tsc.smc")))
    for _ <- 1 to 180 do tsc.frame(false)
    def text(at: Int,n: Int) = tsc.ppu.vram.slice(at,at+n).map(v => (v & 255).toChar).mkString
    require(text(0x901,8) == "test_tsc" && text(0x941,6) == "Passed","snes_test_tsc")
    println("Transfer stack pointer to accumulator (TSC) passed")

    val tests = Seq(
      "demo_irqtest" -> 0x8074, "demo_nmitest" -> 0x803e,
      "test_irq" -> 0x841d, "test_nmi" -> 0x896f,
      "test_irq4209" -> 0x8147, "test_irqb" -> 0x84c3, "test_irq4200" -> 0x865e,
      "test_hdma" -> 0x83c0, "test_hdmasync" -> 0x8446, "test_hdmatiming" -> 0x9524,
      "irq" -> 0x80b1, "nmi" -> 0x808d)
    for (name,exit) <- tests do
      val m = new Machine(Cartridge.load(Path.of("target/rom-tests/timing",name+".smc")))
      val trace = name == "irq" || name == "nmi"
      val stopped = name.startsWith("test_")
      def pc = m.cpu.pc | m.cpu.pb
      var frames = 0
      val limit = if trace || name == "test_hdmasync" then 1100 else 180
      while frames < limit && !m.cpu.stopped && (pc != exit || m.ppu.palette(0) != 0x7c00) do
        m.frame(false)
        frames += 1
      m.frame()
      val details = f"$name frame=$frames pc=$pc%06x color=${m.ppu.palette(0)}%04x"
      require(pc == exit && m.cpu.stopped == stopped,details)
      require(m.ppu.palette(0) == 0x7c00 && m.ppu.pixels(112*512+128) == 0xff0000ff,details)
      if name == "test_irq4209" then
        // This ROM logs data without judging it. Its IRQ handler takes
        // two latches 302 master clocks apart (9 absolute, 2 immediate
        // instructions), well before DRAM refresh.
        val ram = m.cart.ram
        def word(i: Int) = (ram(i)&255) | ((ram(i+1)&255) << 8)
        for i <- 0 until 16 do
          val sample = i*8
          val first = word(sample)
          val delta = word(sample+4)-first
          require(word(sample+2) == 32+i && word(sample+6) == 32+i,details)
          require(first > 0 && first < 58 && (delta == 75 || delta == 76),details)
        require(ram.slice(128,136).forall(_ == 0),details)
      if trace then
        require(m.cart.ram.take(4096).sameElements(m.cart.rom.slice(0x8000,0x9000)),details)
        println(s"$name 4096-byte counter trace matches")
      if name == "test_hdmatiming" then
        // The ROM's own checker stops at 64. Compare the final 32 bytes
        // too: four different alignments of MDMA interrupted by HDMA.
        require(m.cart.ram.take(96).sameElements(m.cart.rom.slice(0x153d,0x153d+96)),details)
      if name == "test_hdmasync" then
        // First sample depends on the 5A22 revision. The table stores
        // v1's $008f, while the ROM explicitly expects $0085 on our v2.
        val expected = m.cart.rom.slice(0x45f,0x45f+2048)
        expected(0) = 0x85.toByte
        require(m.cart.ram.take(2048).sameElements(expected),details)
      println(s"Timing $details OK")
