package scsnes

import java.nio.file.{Files,Path}
import java.nio.charset.StandardCharsets

/** The immutable input identifies a removable pack. Only its working
  * copy is programmed. Commands and status are reset on power-up. */
final class BsMemory(image: Array[Byte]):
  require(image.length >= 0x20000 && image.length <= 0x400000 &&
    Integer.bitCount(image.length) == 1,"BS Memory size")
  val id = Cartridge.digest(image)
  val data = image.clone()
  var dirty = false
  private val mask = data.length-1
  private val info = Array(0x4d,0x50,0,0x10 | Integer.numberOfTrailingZeros(data.length/1024),0,0,0,0,0,0)
  private var status = 0x80
  private var pending, mode = 0
  private var identity = false
  def reset(): Unit =
    status = 0x80
    pending = 0
    mode = 0
    identity = false

  def read(address: Int): Int =
    val offset = address & mask
    mode match
      case 0x70 => status
      case 0x71 => if (offset & 7) == 2 then 0xc0 else status
      case 0x75 if offset >= 0xff00 && offset < 0xff14 && (offset & 1) == 0 =>
        info((offset-0xff00)/2)
      case _ => data(offset) & 255

  // Type 1 pack. A confirmed erase affects a whole 64 KiB sector (or
  // all sectors), whereas programming only pulls individual bits low.
  def write(address: Int,value: Int,writable: Boolean): Unit =
    val offset = address & mask
    val previous = pending
    pending = 0
    previous match
      case 0x10 | 0x40 =>
        if writable then
          val b = (data(offset) & value).toByte
          if b != data(offset) then
            data(offset) = b
            dirty = true
        else status |= 0x12
        mode = 0x70
      case 0x20 | 0xa7 | 0x97 =>
        if value != 0xd0 || !writable then status |= 0x22
        else
          val base = if previous == 0x20 then offset & ~65535 else 0
          val length = if previous == 0x20 then 65536 else data.length
          java.util.Arrays.fill(data,base,base+length,0xff.toByte)
          dirty = true
        mode = 0x70
      case 0x38 => identity = value == 0xd0
      case 0x72 if value == 0x75 && identity => mode = 0x75
      case _ => value match
        case 0xff => reset()
        case 0x50 => status = 0x80
        case 0x70 | 0x71 => mode = value
        case 0x38 | 0x72 | 0x10 | 0x40 | 0x20 | 0xa7 | 0x97 => pending = value
        case _ => ()

final case class BsMedia(mcc: Boolean, direct: Option[Mapping], pack: Option[BsMemory])

object BsMedia:
  val file = "BS-X.bin"
  final class MissingBios(val path: Path) extends IllegalArgumentException(s"BS-X BIOS: $path")
  def bios(bytes: Array[Byte]): Boolean =
    bytes.length == 0x100000 && new String(bytes,0x7fc0,16,StandardCharsets.US_ASCII) == "Satellaview BS-X"

  def slot(bytes: Array[Byte],h: Int): Boolean =
    bytes(h+26) == 0x33 && bytes(h-14) == 'Z' &&
      (h-13 to h-11).forall(i => bytes(i) > 32 && bytes(i) < 127)

  // The pack header stores its mapping at FFD8, where a conventional
  // cartridge stores a small RAM size. Never interpret its date as a chip ID.
  def header(data: Array[Byte]): Option[Mapping] =
    List(Mapping.LoROM,Mapping.HiROM).find { m =>
      val h = m.header
      data.length >= h+64 && data(h+26) == 0x33 &&
        (data(h+24) & 0xef) == (if m == Mapping.LoROM then 0x20 else 0x21) &&
        (data(h+25) & 15) == 0 && ((data(h+22) & 15) == 0 || data(h+22) == -1)
    }

  def firmware(dir: Path): Option[Array[Byte]] =
    val path = dir.resolve(file)
    if !Files.exists(path) then None
    else
      if Files.size(path) != 0x100000 then throw new MissingBios(path)
      val bytes = Files.readAllBytes(path)
      if !bios(bytes) then throw new MissingBios(path)
      Some(bytes)
