package scsnes

import java.nio.file.{Files, Path, StandardCopyOption}
import java.nio.charset.Charset
import java.security.MessageDigest
import java.util.zip.ZipInputStream
import java.util.Locale

enum Mapping(val header: Int):
  case LoROM extends Mapping(0x7fc0)
  case HiROM extends Mapping(0xffc0)
  case ExHiROM extends Mapping(0x40ffc0)

final class Cartridge private (val rom: Array[Byte], val mapping: Mapping, firmwareDir: Option[Path]):
  private val h = mapping.header
  val title = new String(rom, h, 21, Charset.forName("Windows-31J")).trim
  val region = rom(h + 25) & 255
  val pal = (region >= 2 && region <= 12) || region == 17
  val chip = rom(h + 22) & 255
  val fast = (rom(h + 21) & 16) != 0
  val cx4 = chip == 0xf3 && mapping == Mapping.LoROM
  val spc7110 = mapping == Mapping.HiROM && (rom(h+21) & 15) == 10 && (chip == 0xf5 || chip == 0xf9)
  val epson = Option.when(spc7110 && chip == 0xf9)(new EpsonRtc())
  val rtc = Option.when(chip == 0x55)(new Srtc())
  val obc1 = chip == 0x25
  val sdd1 = chip == 0x43 || chip == 0x45
  val superFx = chip >= 0x13 && chip <= 0x1a
  val sa1 = (chip & 0xf0) == 0x30 && (rom(h+21) & 15) == 3
  // DSP-2/3/4 use overlapping type IDs but different map/manufacturer fields.
  val dsp2 = chip == 5 && (rom(h+21) & 255) == 0x20
  val dsp1 = (chip == 3 && (rom(h+21) & 255) != 0x30) ||
    (chip == 5 && (rom(h+21) & 255) != 0x20 && rom(h+26) != 0xb2.toByte)
  val necBoard =
    if dsp1 then Some(NecBoard.Dsp1)
    else if dsp2 then Some(NecBoard.Dsp2)
    else if chip == 5 && rom(h+26) == 0xb2.toByte then Some(NecBoard.Dsp3)
    else if chip == 3 && (rom(h+21) & 255) == 0x30 then Some(NecBoard.Dsp4)
    else if chip == 0xf6 && mapping == Mapping.LoROM then
      Some(if rom.length > 0x80000 then NecBoard.St010 else NecBoard.St011)
    else None
  val necFirmware = for
    board <- necBoard
    dir <- firmwareDir
    firmware <- NecFirmware.load(board,dir)
  yield firmware
  private val seta = necBoard.exists(_.seta)
  val supported = necFirmware.nonEmpty || chip <= 2 || cx4 || spc7110 || rtc.nonEmpty || obc1 || sdd1 || superFx || sa1 || dsp1 || dsp2
  val hardware =
    if cx4 then "CX4"
    else if epson.nonEmpty then "SPC7110 + RTC-4513"
    else if spc7110 then "SPC7110"
    else if rtc.nonEmpty then "S-RTC"
    else if obc1 then "OBC1"
    else if sdd1 then "S-DD1"
    else if superFx then "Super FX"
    else if sa1 then "SA-1"
    else if dsp1 then "DSP-1"
    else if dsp2 then "DSP-2"
    else if necBoard.nonEmpty then necBoard.get.file.toUpperCase(Locale.ROOT)
    else mapping.toString
  def clockDirty: Boolean = rtc.exists(_.dirty) || epson.exists(_.dirty)
  val battery = seta || spc7110 || rtc.nonEmpty || obc1 || chip == 2 || chip == 5 || chip == 0x15 || chip == 0x1a || chip == 0x35 || chip == 0x45
  private val exponent =
    if seta then 2
    else if obc1 || spc7110 then 3
    else if superFx then
      val size = rom(h-3) & 255
      if rom(h+26) == 0x33 && size >= 5 && size <= 7 then size else 5
    else rom(h + 24) & 255
  val ram = new Array[Byte](if exponent >= 1 && exponent <= 8 then 1024 << exponent else 0)
  val id: String = java.util.HexFormat.of.formatHex(MessageDigest.getInstance("SHA-256").digest(rom))

  // Mirror the last, smaller ROM chip separately on non-power-of-two boards.
  private def mirror(addr: Int): Int =
    var a = addr
    var size = rom.length
    var base = 0
    while a >= size do
      val top = Integer.highestOneBit(a)
      a -= top
      if size > top then
        base += top
        size -= top
    base + a

  private val pages = Array.tabulate(1024)(i => mirror(i << 13))
  def linearRom(offset: Int): Int =
    rom(pages((offset >> 13) & 1023) + (offset & 8191)) & 255
  def readRom(address: Int): Int =
    val linear = mapping match
      case Mapping.LoROM => (address >> 1 & 0x3f8000) | (address & 0x7fff)
      case Mapping.HiROM => address & 0x3fffff
      case Mapping.ExHiROM => (address & 0x3fffff) | ((~address >> 1) & 0x400000)
    linearRom(linear)

  def ramIndex(bank: Int, low: Int): Int =
    val b = bank & 127
    if ram.isEmpty || seta || spc7110 || obc1 || sdd1 then -1
    else if mapping == Mapping.LoROM && b >= 0x70 && low < 0x8000 then
      ((b << 15) | low) & (ram.length - 1)
    else if mapping != Mapping.LoROM && b >= 32 && b < 64 && low >= 0x6000 && low < 0x8000 then
      ((b << 13) | (low & 8191)) & (ram.length - 1)
    else -1

  def restore(dir: Path): Unit =
    val file = dir.resolve(id + ".srm")
    if battery && ram.nonEmpty && Files.exists(file) then
      require(Files.size(file) == ram.length, "SRAM size")
      Files.readAllBytes(file).copyToArray(ram)

    epson.foreach { r =>
      val timeFile = dir.resolve(id + ".rtc")
      if Files.exists(timeFile) then
        require(Files.size(timeFile) == 16,"RTC-4513 size")
        r.restore(Files.readAllBytes(timeFile))
    }
    rtc.foreach { r =>
      val timeFile = dir.resolve(id + ".rtc")
      if Files.exists(timeFile) then
        require(Files.size(timeFile) == 8,"S-RTC size")
        r.restore(java.nio.ByteBuffer.wrap(Files.readAllBytes(timeFile)).getLong())
    }

  def save(dir: Path): Unit =
    def persist(extension: String,bytes: Array[Byte]): Unit =
      Files.createDirectories(dir)
      val tmp = Files.createTempFile(dir, id, ".tmp")
      try
        Files.write(tmp, bytes)
        Files.move(tmp, dir.resolve(id + extension), StandardCopyOption.ATOMIC_MOVE, StandardCopyOption.REPLACE_EXISTING)
      finally Files.deleteIfExists(tmp)
    if battery && ram.nonEmpty then persist(".srm",ram)
    epson.filter(_.dirty).foreach { r =>
      persist(".rtc",r.snapshot())
      r.dirty = false
    }
    rtc.filter(_.dirty).foreach { r =>
      persist(".rtc",java.nio.ByteBuffer.allocate(8).putLong(r.savedOffset).array())
      r.dirty = false
    }

object Cartridge:
  private val limit = 8 * 1024 * 1024 + 512
  private def supported(s: String) = s.endsWith(".smc") || s.endsWith(".sfc") || s.endsWith(".fig")
  def load(file: Path): Cartridge = load(file,NecFirmware.home)
  def load(file: Path,firmwareDir: Path): Cartridge =
    val name = file.getFileName.toString.toLowerCase(Locale.ROOT)
    val input = Files.newInputStream(file)
    try
      if name.endsWith(".zip") then
        val zip = new ZipInputStream(input)
        try
          var entry = zip.getNextEntry
          while entry != null && (entry.isDirectory || !supported(entry.getName.toLowerCase(Locale.ROOT))) do
            entry = zip.getNextEntry
          require(entry != null, "ZIP")
          parse(zip.readNBytes(limit + 1),Some(firmwareDir))
        finally zip.close()
      else parse(input.readNBytes(limit + 1),Some(firmwareDir))
    finally input.close()

  def parse(bytes: Array[Byte]): Cartridge = parse(bytes,None)
  private def parse(bytes: Array[Byte],firmwareDir: Option[Path]): Cartridge =
    require(bytes.length <= limit, "ROM > 8 MiB")
    val data = if bytes.length % 8192 == 512 then bytes.drop(512) else bytes
    require(data.length >= 32768 && data.length % 8192 == 0, "ROM size")
    def u(i: Int) = data(i) & 255
    def word(i: Int) = u(i) | (u(i+1) << 8)
    def score(m: Mapping): Int =
      val h = m.header
      val mode = u(h + 21) & 15
      val reset = word(h + 60)
      if reset < 0x8000 then return -100
      val first = u((h & ~0x7fff) + (reset & 0x7fff))
      var s = if first == 0xff || first == 0 then -4 else 1
      if word(h+28) + word(h+30) == 65535 && word(h+30) != 0 then s += 5
      if (m == Mapping.LoROM) == ((mode & 1) == 0 || mode == 3) then s += 3
      if m == Mapping.ExHiROM && mode == 5 then s += 5
      if u(h+23) >= 5 && u(h+23) <= 13 then s += 2
      if Set(0x78,0x18,0x4c,0x5c,0xc2,0x9c,0xa9,0xd8)(first) then s += 4
      s
    val selected = Mapping.values.filter(_.header + 64 <= data.length).maxBy(score)
    require(score(selected) > 0, "ROM header / RESET")
    new Cartridge(data,selected,firmwareDir)
