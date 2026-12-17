package scsnes

import com.google.gson.JsonParser
import com.google.gson.stream.JsonReader
import java.util.zip.ZipFile
import java.io.InputStreamReader
import scala.util.Using
import scala.jdk.CollectionConverters.*

object CpuChecks:
  private class Trace extends Bus:
    val ram = new Array[Byte](1 << 24)
    val events = new Array[Long](65536)
    var n = 0
    def record(a: Int,v: Int,w: Boolean): Unit =
      events(n) = (a.toLong << 9) | (if w then 256 else 0) | v
      n += 1
    def read(a: Int): Int =
      val v = ram(a) & 255
      record(a,v,false)
      v
    def write(a: Int,v: Int): Unit =
      record(a,v,true)
      ram(a) = v.toByte
    override def idle(): Unit =
      events(n) = -1
      n += 1

  def main(args: Array[String]): Unit =
    val t = new Trace
    var total, failures, files, wraps = 0
    Using.resource(new ZipFile("target/65816.zip")) { zip =>
      for entry <- zip.entries.asScala if entry.getName.endsWith(".json") do
        files += 1
        var bad = 0
        Using.resource(new JsonReader(new InputStreamReader(zip.getInputStream(entry),"UTF-8"))) { reader =>
          reader.beginArray()
          while reader.hasNext do
            val test = JsonParser.parseReader(reader).getAsJsonObject
            val initial = test.getAsJsonObject("initial")
            val result = test.getAsJsonObject("final")
            val bus = test.getAsJsonArray("cycles")
            def get(k: String) = initial.get(k).getAsInt
            val c = new Cpu(t)
            c.emulation = get("e") == 1
            c.pc = get("pc"); c.pb = get("pbr") << 16; c.db = get("dbr") << 16
            c.p = get("p"); c.a = get("a"); c.dp = get("d")
            c.x = get("x"); c.y = get("y")
            c.s = if c.emulation then 256 | (get("s") & 255) else get("s")
            for pair <- initial.getAsJsonArray("ram").asScala do
              val p = pair.getAsJsonArray
              t.ram(p.get(0).getAsInt) = p.get(1).getAsByte
            // The generic vectors carry (dp,X) into the next page when D
            // is unaligned. On the 5A22 the high pointer byte wraps in E.
            // Place the same input byte at that address and check the trace.
            val op = t.ram(c.pb | c.pc) & 255
            if c.emulation && (op & 31) == 1 && (c.dp & 255) != 0 then
              val lo = bus.get(4).getAsJsonArray.get(0).getAsInt
              if (lo & 255) == 255 then
                val high = bus.get(5).getAsJsonArray
                val wrapped = lo & 0xff00
                require(high.get(0).getAsInt == ((lo+1) & 65535))
                t.ram(wrapped) = high.get(1).getAsByte
                high.set(0,new com.google.gson.JsonPrimitive(wrapped))
                wraps += 1
            t.n = 0
            var elapsed = 0
            var moving = true
            while moving do
              val start = c.pc
              elapsed += c.step()
              while t.n < elapsed do t.idle()
              moving = (c.opcode == 0x44 || c.opcode == 0x54) && c.pc == start && elapsed < bus.size
            // WAI/STP vectors include one disconnected cycle after halt.
            if op == 0xcb || op == 0xdb then
              require(if op == 0xcb then c.waiting else c.stopped)
              require(bus.get(3).getAsJsonArray.get(2).getAsString == "--------")
              bus.remove(3)
            var error = ""
            def check(k: String,v: Int,expected: Int): Unit =
              if v != expected && error.isEmpty then error = s"$k=$v expected $expected"
            def reg(k: String,v: Int): Unit = check(k,v,result.get(k).getAsInt)
            reg("a",c.a); reg("x",c.x); reg("y",c.y); reg("p",c.p); reg("s",c.s)
            reg("pc",c.pc); reg("pbr",c.pb >> 16); reg("dbr",c.db >> 16)
            reg("d",c.dp); reg("e",if c.emulation then 1 else 0)
            check("cycles",elapsed,bus.size)
            check("events",t.n,bus.size)
            for pair <- result.getAsJsonArray("ram").asScala do
              val p = pair.getAsJsonArray
              check("ram",t.ram(p.get(0).getAsInt) & 255,p.get(1).getAsInt)
            var j = 0
            while j < bus.size && error.isEmpty do
              val b = bus.get(j).getAsJsonArray
              val flags = b.get(2).getAsString
              val event = t.events(j)
              // WDM drives the signature address with VPA/VDA clear in
              // the vectors. SNES bus timing requires a fetch here.
              if op == 0x42 && j == 1 then
                require(flags.startsWith("---r") && b.get(1).isJsonNull)
                check("signature",(event >> 8).toInt,b.get(0).getAsInt << 1)
              else if flags.startsWith("---") then check("idle",event.toInt,-1)
              else
                check("address",(event >> 9).toInt,b.get(0).getAsInt)
                check("write",event.toInt & 256,if flags(3) == 'w' then 256 else 0)
                check("data",event.toInt & 255,b.get(1).getAsInt)
              j += 1
            if error.nonEmpty then
              if bad == 0 then println(test.get("name").getAsString+" "+error)
              bad += 1
              failures += 1
            total += 1
          reader.endArray()
        }
    }
    println(s"65816: $files files, $total tests, $wraps adjusted page wraps, $failures failures")
    require(files == 512 && total == 5080400 && wraps == 264 && failures == 0)
