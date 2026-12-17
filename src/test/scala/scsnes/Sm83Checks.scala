package scsnes

import com.google.gson.{JsonObject,JsonParser}
import java.io.InputStreamReader
import java.nio.charset.StandardCharsets
import java.util.zip.ZipFile
import scala.jdk.CollectionConverters.*
import scala.util.Using

/** Flat-memory instruction checks, independent of the cartridge and LCD.
  * Only compare address and data pins on cycles with a bus request. */
object Sm83Checks:
  private final class Trace extends GbBus:
    val mem = Array.fill(65536)(-1)
    val addresses, data = new Array[Int](8)
    val signals = new Array[String](8)
    var ticks = 0
    def cycle(): Unit =
      signals(ticks) = "---"
      ticks += 1
    def read(a: Int): Int =
      record(a,mem(a),"r-m")
      mem(a)
    def write(a: Int,v: Int): Unit =
      record(a,v,"-wm")
      mem(a) = v
    private def record(a: Int,v: Int,s: String): Unit =
      val i = ticks-1
      addresses(i) = a
      data(i) = v
      signals(i) = s
    def pending = 0
    def acknowledge(mask: Int): Unit = throw new AssertionError("unexpected interrupt")

  private val registers = Array("b","c","d","e","h","l","f","a")
  private def check(test: JsonObject,b: Trace): Unit =
    val name = test.get("name").getAsString
    val cpu = new Sm83(b)
    val start = test.getAsJsonObject("initial")
    val end = test.getAsJsonObject("final")
    val cycles = test.getAsJsonArray("cycles")
    def verify(key: String,value: Int): Unit =
      val expected = end.get(key).getAsInt
      require(value == expected,s"$name $key: $value != $expected")
    b.ticks = 0
    cpu.pc = start.get("pc").getAsInt
    cpu.sp = start.get("sp").getAsInt
    cpu.ime = start.get("ime").getAsInt == 1
    for i <- registers.indices do
      val v = start.get(registers(i)).getAsInt
      if i == 6 then cpu.f = v else cpu.r(i) = v
    for entry <- start.getAsJsonArray("ram").asScala do
      val pair = entry.getAsJsonArray
      b.mem(pair.get(0).getAsInt) = pair.get(1).getAsInt
    cpu.step()
    // The vectors include two idle bus states after HALT and STOP.
    if cpu.halted || cpu.stopped then
      cpu.step()
      cpu.step()
    require(!cpu.locked && b.ticks == cycles.size,s"$name ${b.ticks} M-cycles, expected ${cycles.size}")
    for i <- 0 until b.ticks do
      val row = cycles.get(i).getAsJsonArray
      val request = row.get(2).getAsString
      require(request == b.signals(i),s"$name cycle $i: ${b.signals(i)} != $request")
      if request != "---" then
        require(row.get(0).getAsInt == b.addresses(i) && row.get(1).getAsInt == b.data(i),
          s"$name cycle $i: ${b.addresses(i)} / ${b.data(i)} != $row")
    for i <- registers.indices do verify(registers(i),if i == 6 then cpu.f else cpu.r(i))
    verify("pc",cpu.pc)
    verify("sp",cpu.sp)
    verify("ime",if cpu.ime then 1 else 0)
    for entry <- end.getAsJsonArray("ram").asScala do
      val pair = entry.getAsJsonArray
      val a = pair.get(0).getAsInt
      require(b.mem(a) == pair.get(1).getAsInt,s"$name RAM $a")
      b.mem(a) = -1

  def main(args: Array[String]): Unit =
    val b = new Trace
    var count = 0
    Using.resource(new ZipFile("target/rom-tests/sgb/sm83.zip")) { zip =>
      for e <- zip.entries().asScala if e.getName.endsWith(".json") && e.getName.contains("/v1/") do
        Using.resource(new InputStreamReader(zip.getInputStream(e),StandardCharsets.UTF_8)) { reader =>
          val tests = JsonParser.parseReader(reader).getAsJsonArray
          require(tests.size == 1000,e.getName)
          for test <- tests.asScala do check(test.getAsJsonObject,b)
          count += tests.size
        }
    }
    require(count == 500000,s"SM83 vector count $count")
    println(s"SM83 $count instruction vectors passed including M-cycle bus traces")
