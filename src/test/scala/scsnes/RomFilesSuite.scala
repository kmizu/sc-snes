package scsnes

import java.nio.file.{Files,Path}
import java.util.zip.{ZipEntry,ZipOutputStream}
import scala.jdk.CollectionConverters.*
import scala.util.Using

class RomFilesSuite extends munit.FunSuite:
  private def fixture(layout: Mapping,size: Int): Array[Byte] =
    val data = Array.tabulate[Byte](size)(i => (i >> 15).toByte)
    val h = layout.header
    data(h+21) = (layout match
      case Mapping.LoROM => 0x20
      case Mapping.HiROM => 0x21
      case Mapping.ExHiROM => 0x35).toByte
    data(h+22) = 2
    data(h+23) = (32-Integer.numberOfLeadingZeros(size-1)-10).toByte
    data(h+24) = 3
    data(h+25) = 1
    data(h+28) = 0x12
    data(h+29) = 0x34
    data(h+30) = 0xed.toByte
    data(h+31) = 0xcb.toByte
    data(h+60) = 0
    data(h+61) = 0x80.toByte
    val start = h & ~0x7fff
    val code = Array(0xa9,0x42,0x8d,0x01,0x00,0xdb)
    for i <- code.indices do data(start+i) = code(i).toByte
    data

  private def copier(data: Array[Byte]): Array[Byte] =
    val pages = data.grouped(32768).toVector
    val (even,odd) = pages.indices.partition(_%2 == 0)
    (odd ++ even).iterator.flatMap(i => pages(i)).toArray

  private def temp(test: Path => Unit): Unit =
    val root = Files.createTempDirectory("sc-snes-parts")
    try test(root)
    finally
      Using.resource(Files.list(root))(_.iterator.asScala.foreach(Files.delete(_)))
      Files.delete(root)

  private def zip(path: Path,entries: (String,Array[Byte])*): Unit =
    Using.resource(new ZipOutputStream(Files.newOutputStream(path))) { z =>
      for (name,data) <- entries do
        z.putNextEntry(new ZipEntry(name))
        z.write(data)
        z.closeEntry()
    }

  test("Type 1 bank order is normalized before mapper detection, RESET and save identity"):
    for (layout,size) <- Seq(Mapping.LoROM -> 0x60000,Mapping.HiROM -> 0x300000,Mapping.ExHiROM -> 0x600000) do
      val raw = fixture(layout,size)
      val cart = Cartridge.parse(new Array[Byte](512) ++ copier(raw))
      assertEquals(cart.mapping,layout)
      assertEquals(cart.id,Cartridge.parse(raw).id)
      assert(java.util.Arrays.equals(cart.rom,raw))
      val m = new Machine(cart)
      m.frame(false)
      assertEquals(m.wram(1).toInt,0x42)

  test("A valid raw header wins ties even with a convincing header in the second half"):
    val raw = fixture(Mapping.LoROM,0x40000)
    System.arraycopy(raw,0,raw,raw.length/2,32768)
    assert(Cartridge.parse(raw).rom eq raw)

  test("Numbered parts with individual headers preserve SRAM across file formats"):
    temp { root =>
      val raw = fixture(Mapping.HiROM,0x60000)
      val pieces = copier(raw).grouped(0x20000).toVector
      for (part,i) <- pieces.zipWithIndex do
        val header = if i == 1 then Array.emptyByteArray else new Array[Byte](512)
        Files.write(root.resolve(s"test.${i+1}"),header ++ part)
      val split = Cartridge.load(root.resolve("test.1"),root)
      assert(java.util.Arrays.equals(split.rom,raw))
      split.ram(42) = 77
      split.save(root)
      val plain = Cartridge.parse(raw)
      plain.restore(root)
      assertEquals(plain.ram(42).toInt,77)
    }

  test("ZIP matches only the same directory and stem, in numeric order"):
    temp { root =>
      val raw = fixture(Mapping.LoROM,0x30000)
      val pieces = raw.grouped(65536).toVector
      val path = root.resolve("archive.zip")
      zip(path,"x/game.3" -> pieces(2),"x/Game.1" -> pieces(0),"y/game.2" -> pieces(0),
        "x/GAME.2" -> (new Array[Byte](512) ++ pieces(1)))
      assert(java.util.Arrays.equals(Cartridge.load(path,root).rom,raw))
      zip(path,"x/Game.1" -> pieces(0),"y/game.2" -> pieces(1),"x/game.3" -> pieces(2))
      val ex = intercept[RomFiles.MissingPart](Cartridge.load(path,root))
      assertEquals(ex.name,"x/game.2")
      zip(path,"game.1" -> pieces(0),"game.2" -> pieces(1),"Game.2" -> pieces(2))
      intercept[IllegalArgumentException](Cartridge.load(path,root))
    }

  test("ZIP verifies the CRC of each selected part"):
    temp { root =>
      val path = root.resolve("archive.zip")
      val raw = fixture(Mapping.LoROM,65536)
      zip(path,"game.1" -> raw,"game.2" -> raw)
      val data = Files.readAllBytes(path)
      val central = data.lastIndexOfSlice(Array[Byte](0x50,0x4b,1,2))
      assert(central > 0)
      data(central+16) = (data(central+16) ^ 1).toByte
      Files.write(path,data)
      val error = intercept[IllegalArgumentException](Cartridge.load(path,root))
      assert(error.getMessage.contains("ZIP CRC"))
    }

  test("Reject gaps and apply the size bound to the joined image"):
    temp { root =>
      val path = root.resolve("game.1")
      Files.write(path,fixture(Mapping.LoROM,65536))
      intercept[RomFiles.MissingPart](Cartridge.load(path,root))
      Files.write(root.resolve("game.3"),new Array[Byte](65536))
      intercept[RomFiles.MissingPart](Cartridge.load(path,root))
      Files.write(root.resolve("game.2"),new Array[Byte](RomFiles.limit))
      intercept[IllegalArgumentException](Cartridge.load(path,root))
    }
