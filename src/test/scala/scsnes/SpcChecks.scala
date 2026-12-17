package scsnes

import com.google.gson.JsonParser
import com.google.gson.stream.JsonReader
import java.io.InputStreamReader
import java.util.zip.ZipFile
import scala.jdk.CollectionConverters.*
import scala.util.Using

/** Isolate the instruction engine from the S-SMP's timer and IPL overlays. */
object SpcChecks:
  private class Trace extends Bus:
    val ram = new Array[Int](65536)
    val log = new Array[Int](32)
    var count = 0
    def record(value: Int): Unit =
      log(count) = value
      count += 1
    def read(addr: Int): Int =
      record((addr << 8) | ram(addr))
      ram(addr)
    def write(addr: Int,v: Int): Unit =
      record(0x1000000 | (addr << 8) | v)
      ram(addr) = v
    override def idle(): Unit = record(-1)

  def main(args: Array[String]): Unit =
    val t = new Trace
    val c = new Spc(flatBus=t)
    var total, failures, files = 0
    Using.resource(new ZipFile("target/spc700.zip")) { z =>
      for file <- z.entries.asScala if file.getName.endsWith(".json") do
        files += 1
        var bad = 0
        Using.resource(new JsonReader(new InputStreamReader(z.getInputStream(file),"UTF-8"))) { r =>
          r.beginArray()
          while r.hasNext do
            val test = JsonParser.parseReader(r).getAsJsonObject
            val start = test.getAsJsonObject("initial")
            val end = test.getAsJsonObject("final")
            val bus = test.getAsJsonArray("cycles")
            def get(k: String) = start.get(k).getAsInt
            c.startSgbDriver(get("pc"))
            c.s = get("sp"); c.p = get("psw")
            c.x = get("x"); c.y = get("y"); c.a = get("a")
            for item <- start.getAsJsonArray("ram").asScala do
              val pair = item.getAsJsonArray
              t.ram(pair.get(0).getAsInt) = pair.get(1).getAsInt
            t.count = 0
            val op = t.ram(c.pc)
            var time = c.step()
            if op == 0xef || op == 0xff then time += c.step()+c.step()
            val length = bus.size
            var error = ""
            def check(label: String,v: Int,w: Int): Unit =
              if v != w && error.isEmpty then error = s"$label=$v expected $w"
            def reg(k: String,v: Int): Unit = check(k,v,end.get(k).getAsInt)
            reg("pc",c.pc); reg("sp",c.s); reg("psw",c.p)
            reg("a",c.a); reg("x",c.x); reg("y",c.y)
            check("time",time,length)
            check("count",t.count,length)
            for item <- end.getAsJsonArray("ram").asScala do
              val pair = item.getAsJsonArray
              check("ram",t.ram(pair.get(0).getAsInt),pair.get(1).getAsInt)
            for j <- 0 until length do
              val b = bus.get(j).getAsJsonArray
              val v = t.log(j)
              b.get(2).getAsString match
                case "wait" => check(s"idle$j",v,-1)
                case direction =>
                  check(s"access$j",v >> 8,b.get(0).getAsInt | (if direction == "write" then 65536 else 0))
                  if !b.get(1).isJsonNull then check(s"data$j",v & 255,b.get(1).getAsInt)
            if error.nonEmpty then
              if bad == 0 then println(test.get("name").getAsString+" "+error)
              bad += 1
              failures += 1
            total += 1
          r.endArray()
        }
    }
    println(s"SPC700: $files files, $total tests, $failures failures")
    require(files == 256 && total == 256000 && failures == 0)
