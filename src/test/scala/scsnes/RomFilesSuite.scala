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
      case Mapping.LoROM | Mapping.ExLoROM => 0x20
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
    val result = new Array[Byte](data.length)
    for i <- 0 until data.length/65536 do
      System.arraycopy(data,i*65536+32768,result,i*32768,32768)
      System.arraycopy(data,i*65536,result,data.length/2+i*32768,32768)
    result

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

  private def gameDoctor(linear: Array[Byte]): Array[Byte] =
    val parts = copier(linear).grouped(0x80000).toArray
    Array(0,1,2,5,3,4).map(i => parts(i)).reduce(_ ++ _)

  test("GD24 and Type 1 are distinguished by the mirrored checksum for HiROM and header position for LoROM"):
    for map <- Seq(Mapping.HiROM,Mapping.LoROM) do
      val raw = fixture(map,0x300000)
      raw(0x200007) = 17
      val sum = (raw.iterator ++ raw.iterator.drop(0x200000)).map(_ & 255).sum
      val h = map.header
      raw(h+28) = (~sum).toByte
      raw(h+29) = (~sum >> 8).toByte
      raw(h+30) = sum.toByte
      raw(h+31) = (sum >> 8).toByte
      for data <- Seq(raw,copier(raw),gameDoctor(raw)) do
        val c = Cartridge.parse(data)
        assertEquals(c.mapping,map)
        assert(java.util.Arrays.equals(c.rom,raw))
      raw(h+30) = (sum+1).toByte
      val forced = Cartridge.parse(gameDoctor(raw),RomLayout.GD24)
      assert(java.util.Arrays.equals(forced.rom,raw))

  test("Explicit Type 2 in ZIP restores each MiB independently and preserves SRAM and cross-bank execution"):
    temp { root =>
      val raw = fixture(Mapping.LoROM,0x200000)
      // LDA $A2:8000 reads page 34, not the page at offset $140000.
      Array(0xaf,0,0x80,0xa2,0x8d,1,0,0xdb).map(_.toByte).copyToArray(raw)
      val banks = raw.grouped(65536).toArray
      val order = Array(0,4,8,12,1,5,9,13,2,6,10,14,3,7,11,15)
      val packed = Array(0,16).flatMap(base => order.flatMap(i => banks(base+i)))
      assert(Cartridge.parse(packed).rom eq packed)
      val archive = root.resolve("banks.zip")
      zip(archive,"test.smc" -> (new Array[Byte](512) ++ packed))
      val cart = Cartridge.load(archive,RomLayout.Type2)
      assert(java.util.Arrays.equals(cart.rom,raw))
      val m = new Machine(cart)
      m.frame(false)
      assertEquals(m.wram(1).toInt,34)
      cart.ram(45) = 86
      cart.save(root)
      val plain = Cartridge.parse(raw)
      plain.restore(root)
      assertEquals(plain.ram(45).toInt,86)
    }

  test("Incompatible page counts are rejected when forcing a copier layout"):
    for (format,size) <- Seq(RomLayout.GD24 -> 0x200000,RomLayout.Type2 -> 0x180000,RomLayout.Type1 -> 0x18000) do
      intercept[RomLayout.InvalidSize](Cartridge.parse(fixture(Mapping.LoROM,size),format))

  test("ExLoROM boots above 4 MiB and crosses both halves without aliasing SRAM or WRAM"):
    for size <- Seq(0x600000,0x800000) do
      val raw = fixture(Mapping.ExLoROM,size)
      // Reset in bank 00, jump to bank 80 and move a byte from bank 40 to SRAM.
      Array(0x5c,0,0x80,0x80).map(_.toByte).copyToArray(raw,0x400000)
      Array(0xaf,0x20,0x80,0x40,0x8f,0x10,0,0x70,0xdb).map(_.toByte).copyToArray(raw)
      for image <- Seq(raw,copier(raw)) do
        val cart = Cartridge.parse(image)
        assertEquals(cart.mapping,Mapping.ExLoROM)
        assert(java.util.Arrays.equals(cart.rom,raw))
        val m = new Machine(cart)
        m.frame(false)
        assert(m.cpu.stopped)
        assertEquals(m.read(0xf00010),if size == 0x800000 then 192 else 128)
        assertEquals(m.read(0x008020),128)
        assertEquals(m.read(0x808020),0)
        assertEquals(m.read(0xc00020),64)
        assertEquals(m.read(0xff8020),127)
        assertEquals(m.read(0x7d8020),if size == 0x800000 then 253 else 189)
        m.write(0x7e8020,67)
        assertEquals(m.read(0x7e8020),67)
        assertEquals(cart.ramIndex(0x20,0x6000),-1)

  test("Mirrored checksums disambiguate Type 1 with a valid raw header outside 24 Mbit"):
    for size <- Seq(0x60000,0xa0000,0x180000,0x500000,0x600000) do
      val raw = fixture(Mapping.LoROM,size)
      // Both layouts see the same reset vector, mode and checksum pair.
      System.arraycopy(raw,0,raw,32768,32768)
      val h = Mapping.LoROM.header
      raw(size-1) = 17
      val first = Integer.highestOneBit(size)
      val copies = first/(size-first)
      var checksum = 0
      var i = 0
      while i < size do
        checksum += (raw(i) & 255)*(if i < first then 1 else copies)
        i += 1
      for base <- Seq(h,h+32768) do
        raw(base+28) = (~checksum).toByte
        raw(base+29) = (~checksum >> 8).toByte
        raw(base+30) = checksum.toByte
        raw(base+31) = (checksum >> 8).toByte
      val cart = Cartridge.parse(copier(raw))
      assert(java.util.Arrays.equals(cart.rom,raw),s"size=$size")
      assertEquals(cart.id,Cartridge.parse(raw).id)
      val m = new Machine(cart)
      m.frame(false)
      assertEquals(m.wram(1).toInt,0x42)

  test("Nested mirroring repeats the final chip for both raw and Type 1 checksums"):
    // 7 banks of 64 KiB fill 8 by repeating bank 6. 11 fill 16 by
    // repeating bank 10, then repeating the entire padded four-bank tail.
    for (count,extra) <- Seq(7 -> Seq(6),11 -> Seq(10,8,9,10,10)) do
      val raw = new Array[Byte](count*65536)
      for bank <- 0 until count do raw(65536*bank) = (bank+1).toByte
      val expected = count*(count+1)/2 + extra.map(_+1).sum
      assertEquals(RomLayout.checksums(raw)(RomLayout.Plain),expected)
      assertEquals(RomLayout.checksums(copier(raw))(RomLayout.Type1),expected)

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
