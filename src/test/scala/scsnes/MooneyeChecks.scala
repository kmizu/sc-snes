package scsnes

import java.nio.charset.StandardCharsets
import java.util.zip.ZipFile
import scala.jdk.CollectionConverters.*
import scala.util.Using

/** Run the pinned Mooneye acceptance and mapper tests through the ICD2
  * clock and reset path. Only the GB side is needed for the test protocol. */
object MooneyeChecks:
  private val success = Array(3,5,8,13,21,34)
  private val terminal = "(?m)^..:([0-9a-fA-F]{4}) quit@halt_execution_0\\s*$".r

  def main(args: Array[String]): Unit =
    var acceptance, mapper = 0
    Using.resource(new ZipFile("target/rom-tests/sgb/mooneye.zip")) { zip =>
      def read(name: String) = Using.resource(zip.getInputStream(zip.getEntry(name)))(_.readAllBytes())
      for e <- zip.entries().asScala do
        val name = e.getName
        val accept = name.contains("/acceptance/") && !name.contains("dmg") && !name.contains("mgb")
        val banks = name.contains("/emulator-only/")
        if name.endsWith(".gb") && (accept || banks) then
          val symbols = new String(read(name.stripSuffix(".gb")+".sym"),StandardCharsets.UTF_8)
          val done = terminal.findFirstMatchIn(symbols).getOrElse(sys.error("no quit symbol: "+name))
          val pc = Integer.parseInt(done.group(1),16)
          val game = new GbMedia(read(name),second=name.endsWith("-sgb2.gb"))
          val host = new SuperGameBoy(game,false)
          host.writeHost(0x6003,0x81)
          val gb = host.gb
          val cpu = gb.cpu
          var frames = 0
          while (frames < 26 || cpu.pc != pc) && frames < 900 && !cpu.locked do
            host.run(70224*5)
            frames += 1
          val result = cpu.r.take(6)
          require(cpu.pc == pc && gb.read(pc) == 0x18 && gb.read(pc+1) == 0xfe &&
            result.sameElements(success),
            f"$name after $frames fields PC=${cpu.pc}%04x registers=${result.mkString(",")}")
          if accept then acceptance += 1 else mapper += 1
    }
    require(acceptance == 67 && mapper == 28,s"unexpected Mooneye archive: $acceptance + $mapper")
    println(s"Mooneye SGB $acceptance acceptance and $mapper mapper tests passed")
