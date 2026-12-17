package scsnes

import java.nio.file.Path

/** These diagnostics signal success by displaying blue and either stopping
  * the CPU or entering a final BRA loop. Check the exit path as well as
  * the picture, so a transient color cannot pass a hung test.
  */
object TimingChecks:
  def main(args: Array[String]): Unit =
    val tests = Seq(
      "demo_irqtest" -> 0x8074, "demo_nmitest" -> 0x803e,
      "test_irq" -> 0x841d, "test_nmi" -> 0x896f,
      "test_irqb" -> 0x84c3, "test_irq4200" -> 0x865e)
    for (name,exit) <- tests do
      val m = new Machine(Cartridge.load(Path.of("target/rom-tests/timing",name+".smc")))
      val stopped = !name.startsWith("demo_")
      def pc = m.cpu.pc | m.cpu.pb
      var frames = 0
      while frames < 180 && !m.cpu.stopped && (pc != exit || m.ppu.palette(0) != 0x7c00) do
        m.frame(false)
        frames += 1
      m.frame()
      val details = f"$name frame=$frames pc=$pc%06x color=${m.ppu.palette(0)}%04x"
      require(pc == exit && m.cpu.stopped == stopped,details)
      require(m.ppu.palette(0) == 0x7c00 && m.ppu.pixels(112*512+128) == 0xff0000ff,details)
      println(s"Timing $details OK")
