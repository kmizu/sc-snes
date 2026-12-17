package scsnes

import java.nio.file.{Files,Path}
import java.nio.charset.StandardCharsets
import java.util.zip.{ZipEntry,ZipOutputStream}

class SufamiSuite extends munit.FunSuite:
  private def image(name: String,kb: Int,ram: Int): Array[Byte] =
    val bytes = new Array[Byte](kb*1024)
    "BANDAI SFC-ADX".getBytes(StandardCharsets.US_ASCII).copyToArray(bytes)
    name.getBytes(StandardCharsets.US_ASCII).copyToArray(bytes,16)
    bytes(0x36) = (kb/128).toByte
    bytes(0x37) = (ram/2).toByte
    bytes
  private def code(data: Array[Byte],start: Int,bytes: Int*): Unit =
    bytes.iterator.map(_.toByte).copyToArray(data,start)
  private def bios =
    val bytes = image("SFC-ADX BACKUP",256,0)
    code(bytes,0x7ffc,0x00,0x81)
    code(bytes,0x100,0x5c,0x00,0x81,0x20) // JML $208100
    bytes

  private def temp(test: Path => Unit): Unit =
    val dir = Files.createTempDirectory("sc-snes-turbo")
    try test(dir)
    finally
      val entries = Files.list(dir)
      try entries.forEach(p => Files.delete(p))
      finally entries.close()
      Files.delete(dir)

  test("synthetic BIOS boots slot A and the 65C816 exchanges data with B through mirrored windows") {
    temp { dir =>
      val a = image("GAME A",512,2)
      val b = image("GAME B",1024,8)
      code(a,0x100,0xaf,0x00,0x82,0xdf,0x8f,0x45,0x83,0x60,0x49,0xff,0x8f,0x67,0x85,0xf0,0xdb)
      b(0xf8200) = 0x4a
      Files.write(dir.resolve(SufamiTurbo.file),bios)
      val pa = Files.write(dir.resolve("a.st"),new Array[Byte](512) ++ a)
      val pb = Files.write(dir.resolve("b.st"),b)
      val cart = Cartridge.pair(pa,pb,dir)
      assertEquals(cart.title,"GAME A + GAME B")
      val m = new Machine(cart)
      m.frame()
      assert(m.cpu.stopped)
      assertEquals(m.read(0xe3fb45),0x4a)
      assertEquals(m.read(0x73e567),0xb5)
      assertEquals(m.read(0x98fffd),0x81)
      assertEquals(m.read(0xb08100),0xaf)
      m.write(0x7e8012,0xdc)
      assertEquals(m.read(0x7e8012),0xdc)
      cart.save(dir)
      val reverse = Cartridge.pair(pb,pa,dir)
      reverse.restore(dir)
      val other = new Machine(reverse)
      assertEquals(other.read(0x608567),0xb5)
      assertEquals(other.read(0x708345),0x4a)
      val single = Cartridge.load(pa,dir)
      single.restore(dir)
      assertEquals(new Machine(single).read(0x608345),0x4a)
    }
  }

  test("two copies of one game retain separate SRAM, and a missing slot reads open bus") {
    temp { dir =>
      val a = image("PAIR",512,8)
      Files.write(dir.resolve(SufamiTurbo.file),bios)
      val pa = Files.write(dir.resolve("pair.st"),a)
      val cart = Cartridge.pair(pa,pa,dir)
      val m = new Machine(cart)
      m.write(0x608000,0x45)
      m.write(0x708000,0x98)
      cart.save(dir)
      val next = Cartridge.pair(pa,pa,dir)
      next.restore(dir)
      assertEquals(next.ram(0)&255,0x45)
      assertEquals(next.ram(8192)&255,0x98)
      val solo = new Machine(Cartridge.load(pa,dir))
      solo.write(0x7e0010,0x55)
      assertEquals(solo.read(0x408000),0x55)
      assertEquals(solo.read(0x708000),0x55)
      assertEquals(solo.read(0x648000),0x55)
      assertEquals(solo.read(0x600010),0x55)
    }
  }

  test("combined and split images use the same save key, with no SRAM for ROM-only B") {
    temp { dir =>
      val a = image("GAME A",512,2)
      val b = image("GAME B",512,0)
      val bundle = Array.fill(4)(bios).flatten ++ a ++ a ++ b ++ b
      val combined = Cartridge.parse(bundle)
      assertEquals(combined.ram.length,2048)
      val m = new Machine(combined)
      m.write(0x608022,92)
      m.write(0x708022,13)
      assertEquals(m.read(0x408015),'B'.toInt)
      combined.save(dir)
      val zip = dir.resolve("mini.zip")
      val out = new ZipOutputStream(Files.newOutputStream(zip))
      try
        out.putNextEntry(new ZipEntry("mini.ST"))
        out.write(a)
      finally out.close()
      intercept[SufamiTurbo.MissingBios](Cartridge.load(zip,dir))
      Files.write(dir.resolve(SufamiTurbo.file),bios)
      val single = Cartridge.load(zip,dir)
      single.restore(dir)
      assertEquals(single.ram(0x22)&255,92)
      assertEquals(single.id,combined.id)
    }
  }

  test("reject an invalid base, malformed sizes and an extra slot over an embedded pair") {
    temp { dir =>
      val a = Files.write(dir.resolve("a.st"),image("A",512,0))
      Files.write(dir.resolve(SufamiTurbo.file),new Array[Byte](0x40000))
      intercept[SufamiTurbo.MissingBios](Cartridge.load(a,dir))
      Files.write(dir.resolve(SufamiTurbo.file),bios)
      val bad = image("B",512,2)
      bad(0x36) = 8
      val b = Files.write(dir.resolve("b.st"),bad)
      intercept[IllegalArgumentException](Cartridge.pair(a,b,dir))
      val pair = Files.write(dir.resolve("pair.sfc"),Array.fill(4)(bios).flatten ++ image("A",1024,0) ++ image("B",512,2))
      intercept[IllegalArgumentException](Cartridge.pair(pair,b,dir))
    }
  }
