package scsnes

import java.nio.file.{Files,Path}
import java.nio.charset.{Charset,StandardCharsets}

/** Bandai's base cassette. The BIOS owns the reset and interrupt vectors.
  * Two independent mini-cartridges occupy the upper halves of LoROM banks.
  * The contiguous RAM array is for change detection, not the on-disk layout.
  */
final class SufamiTurbo private(val bios: Array[Byte],a: SufamiTurbo.Slot,b: Option[SufamiTurbo.Slot]):
  val title = a.title + b.fold("")(s => " + "+s.title)
  val ram = new Array[Byte](a.size + b.fold(0)(_.size))
  val id = a.id
  val saves: List[(String,Int,Int)] =
    val first = (a.id,0,a.size)
    val second = b.map(s => (if s.id == id then id+".p2" else s.id,a.size,s.size))
    (first :: second.toList).filter(_._3 > 0)

  def ramIndex(bank: Int,lo: Int): Int =
    if lo < 0x8000 then return -1
    val offset = ((bank & 3) << 15) | (lo & 0x7fff)
    (bank & 0x7c) match
      case 0x60 if a.size != 0 => offset % a.size
      case 0x70 if ram.length > a.size => a.size + offset % (ram.length-a.size)
      case _ => -1

  def read(addr: Int,openBus: Int): Int =
    if (addr & 0x8000) == 0 then return openBus
    val offset = ((addr >> 1) & 0xf8000) | (addr & 0x7fff)
    ((addr >> 21) & 3) match
      case 0 => bios(offset & 0x3ffff) & 255
      case 1 => a.read(offset)
      case 2 => b.fold(openBus)(_.read(offset))
      case _ =>
        val i = ramIndex(addr >> 16,addr & 65535)
        if i >= 0 then ram(i) & 255 else openBus

object SufamiTurbo:
  val file = "stbios.bin"
  final class MissingBios(val path: Path) extends IllegalArgumentException(s"Sufami Turbo BIOS: $path")
  private def field(bytes: Array[Byte],off: Int,s: String): Boolean =
    bytes.length >= off+s.length && new String(bytes,off,s.length,StandardCharsets.US_ASCII) == s
  def matches(bytes: Array[Byte]): Boolean = field(bytes,0,"BANDAI SFC-ADX")
  private def base(bytes: Array[Byte]) = matches(bytes) && field(bytes,16,"SFC-ADX BACKUP")

  private class Slot(data: Array[Byte]):
    require(matches(data) && !base(data) && data.length >= 64,"Sufami Turbo mini-cartridge")
    private val length = (data(0x36)&255) << 17
    require((length == 0x80000 || length == 0x100000) && data.length >= length,"Sufami Turbo ROM size")
    val size = (data(0x37)&255) << 11
    require(size <= 0x20000,"Sufami Turbo SRAM size")
    val id = Cartridge.digest(data.take(length))
    val title = new String(data,16,14,Charset.forName("Windows-31J")).trim
    def read(offset: Int): Int = data(offset & (length-1)) & 255

  def load(data: Array[Byte],second: Option[Array[Byte]],dir: Path): SufamiTurbo =
    val combined = base(data)
    val bios =
      if combined then data.take(0x40000)
      else
        val path = dir.resolve(file)
        if !Files.isRegularFile(path) || Files.size(path) != 0x40000 then throw new MissingBios(path)
        val bytes = Files.readAllBytes(path)
        if !base(bytes) then throw new MissingBios(path)
        bytes
    val a = new Slot(if combined then data.slice(0x100000,0x200000) else data)
    val embedded = Option.when(combined && data.length > 0x200000)(data.drop(0x200000)).filter(matches)
    require(second.isEmpty || embedded.isEmpty,"Sufami Turbo slot B already populated")
    new SufamiTurbo(bios,a,second.orElse(embedded).map(new Slot(_)))
