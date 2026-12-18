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
  // Type 1 command sequencing and register layout:
  // https://raw.githubusercontent.com/ares-emulator/ares/master/ares/sfc/slot/bsmemory/bsmemory.cpp
  private val pages = Array.ofDim[Int](2,256)
  private val locks = new Array[Boolean](data.length >> 16)
  private val erases = new Array[Int](locks.length)
  private[scsnes] var metadataDirty = false
  def needsSave: Boolean = dirty || metadataDirty

  // BSM1 followed by one big-endian word per sector, lock in bit 31.
  private val magic = 0x42534d31
  private[scsnes] def metadataSize = 4 + 4*locks.length
  private[scsnes] def metadata: Array[Byte] =
    val out = java.nio.ByteBuffer.allocate(metadataSize).putInt(magic)
    for i <- locks.indices do out.putInt(erases(i) | (if locks(i) then Int.MinValue else 0))
    out.array()

  private[scsnes] def restoreMetadata(bytes: Array[Byte]): Unit =
    val in = java.nio.ByteBuffer.wrap(bytes)
    require(bytes.length == metadataSize && in.getInt() == magic,"BS Memory metadata")
    for i <- locks.indices do
      val word = in.getInt()
      locks(i) = word < 0
      erases(i) = word & Int.MaxValue
    metadataDirty = false

  private def uploadHistory(): Unit =
    val buffer = pages(page)
    buffer(6) = 6
    buffer(7) = 0
    for i <- erases.indices do
      // The 1 MiB chip uses four groups of four records. Larger
      // chips use the gaps between groups and then between records.
      val pos = ((i & 3) << 3) | ((i & 12) << 4) | ((i & 16) << 1) | ((i & 32) >> 3)
      val word = erases(i) | Int.MinValue
      for b <- 0 until 4 do buffer(pos+b) = (word >>> (8*b)) & 255
    page ^= 1
  private val reported = Array.fill(locks.length)(true)
  private val failed = new Array[Boolean](locks.length)
  private var page, first, remaining = 0
  private var firstOdd = false
  def reset(): Unit =
    clearErrors()
    pending = 0
    remaining = 0
    mode = 0
    page = 0
    java.util.Arrays.fill(reported,true)

  private def clearErrors(): Unit =
    status = 0x80
    java.util.Arrays.fill(failed,false)

  def read(address: Int): Int =
    val offset = address & mask
    mode match
      case 0x70 => status
      case 0x71 =>
        val block = offset >> 16
        (offset & 65535) match
          case 2 => (if reported(block) then 0x80 else 0xc0) | (if failed(block) then 32 else 0)
          case 4 => 0x80 | page | (if status != 0x80 then 32 else 0)
          case _ => 0
      case 0x75 => pages(page)(offset & 255)
      case 0x90 =>
        if offset == 0 then 0xb0
        else if offset == 1 then (if data.length <= 0x100000 then 0xa8 else 0x88)
        else if (offset & 7) == 2 then 0x63 else 0x20
      case _ => data(offset) & 255

  private def program(offset: Int,value: Int,writable: Boolean): Unit =
    // MCC gates command delivery separately. Its external write pin
    // overrides the lock latched at reset, refresh, erase or lock.
    if !writable && reported(offset >> 16) then
      failed(offset >> 16) = true
      status |= 0x12
    else
      val b = (data(offset) & value).toByte
      if b != data(offset) then
        data(offset) = b
        dirty = true

  def write(address: Int,value: Int,writable: Boolean): Unit =
    val offset = address & mask
    val block = offset >> 16
    if remaining > 0 then
      pages(page)(offset & 255) = value
      remaining -= 1
      return
    val previous = pending
    pending = 0
    previous match
      case 0x10 | 0x40 =>
        program(offset,value,writable)
        mode = 0x70
      case 0x20 | 0xa7 =>
        if value != 0xd0 then
          status |= 0x22
          failed(block) = true
        else
          val start = if previous == 0x20 then block else 0
          val end = if previous == 0x20 then block+1 else locks.length
          // A protected sector is skipped even during a whole-pack erase.
          for i <- start until end if writable || !reported(i) do
            java.util.Arrays.fill(data,i << 16,(i+1) << 16,0xff.toByte)
            locks(i) = false
            reported(i) = false
            if erases(i) < Int.MaxValue then erases(i) += 1
            metadataDirty = true
            dirty = true
        mode = 0x70
      case 0x38 | 0x77 | 0x97 | 0x99 =>
        if value != 0xd0 then status |= 0x30
        else if previous == 0x99 then uploadHistory()
        else if previous == 0x97 then Array.copy(locks,0,reported,0,locks.length)
        else if previous == 0x38 then
          for i <- info.indices do pages(page)(2*i) = info(i)
          page ^= 1
        else if writable then
          if !locks(block) then metadataDirty = true
          locks(block) = true
          reported(block) = true
        else
          failed(block) = true
          status |= 0x12
      case 0x74 => pages(page)(offset & 255) = value
      case 0xe0 | 0x0c | 0xfb =>
        first = value
        firstOdd = (offset & 1) != 0
        pending = previous | 0x100
      case 0x1fb =>
        // The first address selects byte order, the second selects the
        // destination pair. Toggling A0 keeps both bytes in one sector.
        val dest = if firstOdd then offset ^ 1 else offset
        program(dest,first,writable)
        program(dest ^ 1,value,writable)
        mode = 0x70
      // Counts encode length minus one. Load is little endian, while
      // page program selects the byte lanes by the first address.
      case 0x1e0 => remaining = 1 + first + (value << 8)
      case 0x10c =>
        val count = if firstOdd then (first << 8) | value else first | (value << 8)
        var i = 0
        while i <= count do
          program((offset+i)&mask,pages(page)((offset+i)&255),writable)
          i += 1
        page ^= 1
        mode = 0x70
      case _ => value match
        case 0xff => mode = 0
        case 0x50 => clearErrors()
        case 0x70 | 0x71 | 0x75 | 0x90 => mode = value
        case 0x72 => page ^= 1
        case 0x38 | 0x77 | 0x74 | 0xe0 | 0x0c | 0xfb | 0x10 | 0x40 | 0x20 | 0xa7 | 0x97 | 0x99 => pending = value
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
