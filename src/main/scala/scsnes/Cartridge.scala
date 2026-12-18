package scsnes

import java.nio.file.{Files, Path, StandardCopyOption}
import java.nio.charset.Charset
import java.security.MessageDigest
import java.util.Locale

enum Mapping(val header: Int):
  case LoROM extends Mapping(0x7fc0)
  case HiROM extends Mapping(0xffc0)
  case ExHiROM extends Mapping(0x40ffc0)
  case ExLoROM extends Mapping(0x407fc0)
  def lowBanks: Boolean = this == LoROM || this == ExLoROM

final class Cartridge private (val rom: Array[Byte], val mapping: Mapping, firmwareDir: Option[Path],
    val turbo: Option[SufamiTurbo] = None, val bs: Option[BsMedia] = None, val gb: Option[GbMedia] = None):
  private val mcc = bs.exists(_.mcc)
  val pack = bs.flatMap(_.pack)
  def channels: Path = firmwareDir.getOrElse(NecFirmware.home).resolve("satellaview")
  private val h = mapping.header
  val title = gb.map(_.title).getOrElse(turbo.fold(new String(rom, h, if bs.exists(_.direct.isDefined) then 16 else 21, Charset.forName("Windows-31J")).trim)(_.title))
  val region = if mcc || turbo.isDefined then 0 else rom(h + 25) & 255
  val pal = (region >= 2 && region <= 12) || region == 17
  val chip = if mcc || turbo.isDefined then 0 else rom(h + 22) & 255
  val fast = mcc || turbo.isDefined || (rom(h + 21) & 16) != 0
  val cx4 = chip == 0xf3 && mapping == Mapping.LoROM
  val st018 = chip == 0xf5 && mapping == Mapping.LoROM
  val ipl = firmwareDir.map(_.resolve("ipl.rom")).filter(Files.isRegularFile(_)).map { path =>
    require(Files.size(path) == 64,"SPC700 IPL size")
    Files.readAllBytes(path).map(_ & 255)
  }
  val armFirmware = if st018 then firmwareDir.flatMap(St018.firmware) else None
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
  val supported = gb.nonEmpty || armFirmware.nonEmpty || necFirmware.nonEmpty || chip <= 2 || cx4 || spc7110 || rtc.nonEmpty || obc1 || sdd1 || superFx || sa1 || dsp1 || dsp2
  val hardware =
    if gb.nonEmpty then (if gb.get.second then "Super Game Boy 2" else "Super Game Boy")
    else if mcc then "Satellaview BS-X"
    else if bs.nonEmpty then (if sa1 then "SA-1" else mapping.toString) + " + BS Memory"
    else if turbo.nonEmpty then "Sufami Turbo"
    else if st018 then "ST018"
    else if cx4 then "CX4"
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
  def clockDirty: Boolean = gb.flatMap(_.rtc).exists(_.dirty) || rtc.exists(_.dirty) || epson.exists(_.dirty)
  val battery = gb.exists(_.battery) || mcc || st018 || turbo.exists(_.ram.nonEmpty) || seta || spc7110 || rtc.nonEmpty || obc1 || chip == 2 || chip == 5 || chip == 0x15 || chip == 0x1a || chip == 0x35 || chip == 0x45
  private val exponent =
    if mcc then 5
    else if seta then 2
    else if obc1 || spc7110 then 3
    else if superFx then
      val size = rom(h-3) & 255
      if rom(h+26) == 0x33 && size >= 5 && size <= 7 then size else 5
    else rom(h + 24) & 255
  val ram = gb.map(_.ram).getOrElse(turbo.fold(new Array[Byte](if exponent >= 1 && exponent <= 8 then 1024 << exponent else 0))(_.ram))
  val id: String = gb.map(_.id).getOrElse(turbo.fold(Cartridge.digest(rom))(_.id))
  private val saves = turbo.fold(if battery && ram.nonEmpty then List((id,0,ram.length)) else Nil)(_.saves)

  // Some homebrew images omit padding after the last 1 KiB block.
  private val pages = Array.tabulate(8192)(i => Cartridge.mirror(i << 10,rom.length))
  def linearRom(offset: Int): Int =
    rom(pages((offset >> 10) & 8191) + (offset & 1023)) & 255
  def readRom(address: Int): Int =
    val linear = mapping match
      case Mapping.LoROM => (address >> 1 & 0x3f8000) | (address & 0x7fff)
      case Mapping.ExLoROM =>
        // A15 is omitted like LoROM. A23 selects the opposite 4 MiB half.
        ((~address >> 1) & 0x400000) | ((address >> 1) & 0x3f8000) | (address & 0x7fff)
      case Mapping.HiROM => address & 0x3fffff
      case Mapping.ExHiROM => (address & 0x3fffff) | ((~address >> 1) & 0x400000)
    linearRom(linear)

  // Older LoROM boards do not decode A15 for SRAM. The header has no
  // board revision, so use both the advertised and actual ROM sizes.
  private val fullBankRam = mapping == Mapping.LoROM && bs.isEmpty &&
    (chip == 1 || chip == 2) && rom.length <= 0x200000 &&
    (rom(h+23) & 255) <= 11 && ram.length <= 0x8000

  def ramIndex(bank: Int, low: Int): Int =
    val b = bank & 127
    if gb.nonEmpty then -1
    else if turbo.nonEmpty then turbo.get.ramIndex(bank,low)
    else if ram.isEmpty || seta || spc7110 || obc1 || sdd1 then -1
    else if mapping.lowBanks && b >= 0x70 && (low < 0x8000 || fullBankRam) then
      ((b << 15) | (low & 0x7fff)) & (ram.length - 1)
    else if !mapping.lowBanks && b >= 32 && b < 64 && low >= 0x6000 && low < 0x8000 then
      ((b << 13) | (low & 8191)) & (ram.length - 1)
    else -1

  def restore(dir: Path): Unit =
    pack.foreach { p =>
      val meta = dir.resolve(p.id+".bsmeta")
      if Files.exists(meta) then
        require(Files.size(meta) == p.metadataSize,"BS Memory metadata size")
        p.restoreMetadata(Files.readAllBytes(meta))
      val file = dir.resolve(p.id+".bsflash")
      if Files.exists(file) then
        require(Files.size(file) == p.data.length,"BS Memory size")
        Files.readAllBytes(file).copyToArray(p.data)
        p.dirty = false
    }
    for (key,start,length) <- saves do
      val file = dir.resolve(key + ".srm")
      if Files.exists(file) then
        require(Files.size(file) == length, "SRAM size")
        Files.readAllBytes(file).copyToArray(ram,start,length)

    gb.flatMap(_.rtc).foreach { r =>
      val timeFile = dir.resolve(id+".rtc")
      if Files.exists(timeFile) then
        require(Files.size(timeFile) == 17,"GB RTC size")
        r.restore(Files.readAllBytes(timeFile))
    }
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
    def persist(extension: String,bytes: Array[Byte],key: String = id): Unit =
      Files.createDirectories(dir)
      val tmp = Files.createTempFile(dir, id, ".tmp")
      try
        Files.write(tmp, bytes)
        Files.move(tmp, dir.resolve(key + extension), StandardCopyOption.ATOMIC_MOVE, StandardCopyOption.REPLACE_EXISTING)
      finally Files.deleteIfExists(tmp)
    pack.filter(_.needsSave).foreach { p =>
      if p.dirty then persist(".bsflash",p.data,p.id)
      if p.metadataDirty then persist(".bsmeta",p.metadata,p.id)
      p.dirty = false
      p.metadataDirty = false
    }
    for (key,start,length) <- saves do persist(".srm",ram.slice(start,start+length),key)
    gb.flatMap(_.rtc).filter(_.dirty).foreach { r =>
      persist(".rtc",r.snapshot())
      r.dirty = false
    }
    epson.filter(_.dirty).foreach { r =>
      persist(".rtc",r.snapshot())
      r.dirty = false
    }
    rtc.filter(_.dirty).foreach { r =>
      persist(".rtc",java.nio.ByteBuffer.allocate(8).putLong(r.savedOffset).array())
      r.dirty = false
    }

object Cartridge:
  // Mirror the last, smaller ROM chip separately on non-power-of-two boards.
  private[scsnes] def mirror(addr: Int,length: Int): Int =
    var a = addr
    var size = length
    var base = 0
    while a >= size do
      val top = Integer.highestOneBit(a)
      a -= top
      if size > top then
        base += top
        size -= top
    base + a

  private[scsnes] def digest(data: Array[Byte]): String =
    java.util.HexFormat.of.formatHex(MessageDigest.getInstance("SHA-256").digest(data))
  import RomFiles.read
  private val limit = RomFiles.limit + 512
  def load(file: Path): Cartridge = load(file,NecFirmware.home)
  def load(file: Path,firmwareDir: Path): Cartridge = load(file,firmwareDir,RomLayout.Auto)
  def load(file: Path,layout: RomLayout): Cartridge = load(file,NecFirmware.home,layout)
  private def load(file: Path,firmwareDir: Path,layout: RomLayout): Cartridge =
    val (bytes,name) = read(file)
    if layout != RomLayout.Auto then
      require(!Seq(".st",".gb",".sgb",".bs").exists(name.endsWith),"SNES ROM required")
      return parse(bytes,Some(firmwareDir),layout=layout)
    if name.endsWith(".gb") || name.endsWith(".sgb") then
      val (bios,game) = SuperGameBoy.load(bytes,firmwareDir)
      new Cartridge(bios,Mapping.LoROM,Some(firmwareDir),gb=Some(game))
    else parse(bytes,Some(firmwareDir),name.endsWith(".bs"))
  def pair(first: Path,second: Path,firmwareDir: Path = NecFirmware.home): Cartridge =
    val base = normalize(read(first)._1)
    val other = normalize(read(second)._1)
    if SufamiTurbo.matches(base) then
      val t = SufamiTurbo.load(base,Some(other),firmwareDir)
      new Cartridge(t.bios,Mapping.LoROM,None,Some(t))
    else
      val cart = parse(base,Some(firmwareDir))
      val slot = cart.bs.filter(_.pack.isEmpty).getOrElse(throw new IllegalArgumentException("No BS Memory slot"))
      new Cartridge(cart.rom,cart.mapping,Some(firmwareDir),bs=Some(slot.copy(pack=Some(new BsMemory(other)))))
  def parse(bytes: Array[Byte]): Cartridge = parse(bytes,None)
  def parse(bytes: Array[Byte],layout: RomLayout): Cartridge = parse(bytes,None,layout=layout)
  private def normalize(bytes: Array[Byte]): Array[Byte] =
    require(bytes.length <= limit, "ROM > 8 MiB")
    val data = if bytes.length % 1024 == 512 then bytes.drop(512) else bytes
    require(data.length >= 32768 && data.length <= limit-512 && data.length % 1024 == 0, "ROM size")
    data

  private def parse(bytes: Array[Byte],firmwareDir: Option[Path],bsFile: Boolean = false,
                    layout: RomLayout = RomLayout.Auto): Cartridge =
    val data = normalize(bytes)
    if !layout.accepts(data.length) then throw new RomLayout.InvalidSize(layout)
    if layout != RomLayout.Auto then return standard(data,firmwareDir,layout)
    def dir = firmwareDir.getOrElse(NecFirmware.home)
    if BsMedia.bios(data) then
      return new Cartridge(data,Mapping.LoROM,firmwareDir,bs=Some(BsMedia(true,None,None)))
    val header = BsMedia.header(data)
    if bsFile || header.nonEmpty then
      val pack = new BsMemory(data)
      val bios = firmwareDir.flatMap(BsMedia.firmware)
      val direct = if bios.isDefined then None else
        header.filter(m => data(m.header+61) < 0 && (data(m.header+25) & 0x60) == 0)
      if bios.isEmpty && direct.isEmpty then throw new BsMedia.MissingBios(dir.resolve(BsMedia.file))
      val slot = BsMedia(true,direct,Some(pack))
      return new Cartridge(bios.getOrElse(data),direct.getOrElse(Mapping.LoROM),firmwareDir,bs=Some(slot))
    if SufamiTurbo.matches(data) then
      val t = SufamiTurbo.load(data,None,firmwareDir.getOrElse(NecFirmware.home))
      return new Cartridge(t.bios,Mapping.LoROM,None,Some(t))
    standard(data,firmwareDir,layout)

  private def standard(data: Array[Byte],firmwareDir: Option[Path],layout: RomLayout): Cartridge =
    import RomLayout.*
    def score(m: Mapping,order: RomLayout): Int =
      def u(i: Int) = data(order.source(i,data.length)) & 255
      def word(i: Int) = u(i) | (u(i+1) << 8)
      val h = m.header
      val mode = u(h + 21) & 15
      val reset = word(h + 60)
      if reset < 0x8000 then return -100
      val first = u((h & ~0x7fff) + (reset & 0x7fff))
      var s = if first == 0xff || first == 0 then -4 else 1
      if word(h+28) + word(h+30) == 65535 && word(h+30) != 0 then s += 5
      val matching = m match
        case Mapping.LoROM => (mode & 1) == 0 && mode != 10 || mode == 3
        case Mapping.HiROM => mode == 1 || mode == 10 || mode == 5
        case Mapping.ExHiROM => mode == 5
        case Mapping.ExLoROM => mode == 0 || mode == 2
      if m == Mapping.ExLoROM then
        // Avoid treating arbitrary data in large coprocessor ROMs as a header.
        if !matching || (u(h+21) & 0xe0) != 0x20 || u(h+22) > 2 then return -100
        if u(h+23) == 13 then s += 3
      if matching then s += 3
      if layout == Auto && order != Plain && (!matching || (u(h+21) & 0xe0) != 0x20) then return -100
      if m == Mapping.ExHiROM && mode == 5 then s += 5
      if u(h+23) >= 5 && u(h+23) <= 13 then s += 2
      if Set(0x78,0x18,0x4c,0x5c,0xc2,0x9c,0xa9,0xd8)(first) then s += 4
      s
    val options = Mapping.values.filter(_.header + 64 <= data.length)
    // Type 2 never moves the first bank, so the header cannot identify it.
    val orders = if layout != Auto then Seq(layout) else Seq(Plain,Type1,GD24).filter(_.accepts(data.length))
    val candidates = for
      order <- orders
      m <- options
      value = score(m,order)
      if value > 0 && (layout != Auto || order == Plain || value >= 10)
    yield (order,m,value)
    require(candidates.nonEmpty,"ROM header / RESET")
    lazy val checksum = RomLayout.checksums(data)
    def rank(candidate: (RomLayout,Mapping,Int)): (Int,Int) =
      val (order,m,value) = candidate
      if orders.size == 1 || candidates.size == 1 then return (0,value)
      val h = order.source(m.header,data.length)
      def word(i: Int) = (data(h+i) & 255) | ((data(h+i+1) & 255) << 8)
      val correct = word(28)+word(30) == 65535 && word(30) == checksum(order)
      (if correct then 1 else 0,value)
    val (order,selected,_) = candidates.maxBy(rank)
    val rom = order.decode(data)
    val slot = Option.when(BsMedia.slot(rom,selected.header))(BsMedia(false,None,None))
    new Cartridge(rom,selected,firmwareDir,bs=slot)
