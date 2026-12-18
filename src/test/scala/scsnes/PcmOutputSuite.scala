package scsnes

import java.lang.reflect.Proxy
import javax.sound.sampled.SourceDataLine

class PcmOutputSuite extends munit.FunSuite:
  test("prime, retry short writes in order and discard the pending tail on pause") {
    val sink = new java.io.ByteArrayOutputStream
    var free = 12800
    var started = false
    var limit = 2048
    val line = Proxy.newProxyInstance(getClass.getClassLoader,Array(classOf[SourceDataLine]),
      (_,method,args) => method.getName match
        case "getBufferSize" => Int.box(12800)
        case "available" => Int.box(free)
        case "start" => started = true; null
        case "stop" => started = false; null
        case "flush" => sink.reset(); free = 12800; null
        case "write" =>
          val requested = args(2).asInstanceOf[Int]
          assert(requested <= free && requested % 4 == 0)
          val count = limit.min(requested)
          sink.write(args(0).asInstanceOf[Array[Byte]],args(1).asInstanceOf[Int],count)
          free -= count
          Int.box(count)
        case other => fail(other)
    ).asInstanceOf[SourceDataLine]
    val out = new PcmOutput(line)
    val block = Array.tabulate[Byte](2048)(i => (i/4).toByte)
    for _ <- 1 to 3 do out.submit(block,block.length)
    assert(!started)
    out.submit(block,block.length)
    assert(started)
    free = 0
    out.submit(block,block.length)
    assert(!out.ready)
    free = 2048
    limit = 500
    for _ <- 1 to 4 do assert(!out.ready)
    assert(out.ready)
    assertEquals(sink.toByteArray.toList,List.fill(5)(block.toList).flatten)
    out.submit(block,block.length)
    out.flush()
    assert(!started && out.ready)
    assertEquals(sink.size(),0)
  }
