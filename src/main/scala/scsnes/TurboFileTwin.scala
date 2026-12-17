package scsnes

import java.nio.file.{Files,Path,StandardCopyOption}

/** ASCII Turbo File Twin. D0 shifts the device report, D1 carries storage
  * data. WRIO supplies the bit written on a clock or a falling strobe.
  * Protocol: https://snes.nesdev.org/wiki/Turbo_File_Twin
  */
final class TurboFileTwin(path: Option[Path] = None):
  private val capacity = 128*1024
  private val size = capacity+4*8192
  private lazy val bytes = path.filter(p => Files.exists(p)) match
    case Some(p) =>
      require(Files.size(p) == size,s"Invalid Turbo File Twin size: $p")
      val data = Files.readAllBytes(p)
      require(data.length == size)
      data
    case None => Array.fill[Byte](size)(-1)
  private var dirty = false
  var protectedMode = false
  private var bank = 0
  private var report, position, input, count, shift, lastByte, operation = 0
  private var first, written, unlocked = false
  private var counter = 0

  def select(index: Int): Unit =
    require(index >= 0 && index <= 4)
    if bank != index then
      bank = index
      reset()

  def reset(): Unit =
    report = 0; position = 0; input = 0; count = 0; operation = 0
    shift = 0; lastByte = 0; first = false; unlocked = false; counter = 0

  private def store(at: Int,value: Int): Unit =
    if !protectedMode && bytes(at) != value.toByte then
      bytes(at) = value.toByte
      dirty = true

  def save(): Unit =
    if dirty then path.foreach { p =>
      val dir = p.toAbsolutePath.getParent
      Files.createDirectories(dir)
      val tmp = Files.createTempFile(dir,"tft-",".tmp")
      try
        Files.write(tmp,bytes)
        Files.move(tmp,p,StandardCopyOption.REPLACE_EXISTING,StandardCopyOption.ATOMIC_MOVE)
        dirty = false
      finally Files.deleteIfExists(tmp)
    }

  private def legacyAddress = capacity+(bank-1)*8192+(position >> 3)

  def latch(bit: Int): Unit =
    if bank != 0 then
      if unlocked then
        val mask = 1 << (position & 7)
        val at = legacyAddress
        store(at,if bit == 0 then bytes(at) & ~mask else bytes(at) | mask)
        position = (position+1) & 65535
      report = (if counter == 15 then 0x001e else 0x000e) << 16 | 65535
    else
      // Command and address occupy the last 28 input clocks, LSB first.
      if operation == 0 then
        val cmd = input & 255
        if count >= 28 && (cmd == 0x24 || cmd == 0x75) then
          operation = cmd
          position = (input >>> 8) & (capacity-1)
          first = true
          written = false
      else if first then
        if count != 0 then operation = 0
        first = false
      else if operation == 0x24 then
        if count != 0 then operation = 0
        else
          lastByte = bytes(position) & 255
          position = (position+1) & (capacity-1)
      else if count == 0 then operation = 0
      else
        store(position,lastByte)
        written = true
        position = (position+1) & (capacity-1)
      shift = lastByte
      report = 0x000efe00 | (if protectedMode then 16 else 0) |
        (if operation == 0x24 then 64 else if operation == 0x75 && !written then 128 else 0)
    input = 0
    count = 0

  def read(high: Boolean,bit: Int): Int =
    val id = if high then 0 else report >>> 31
    if !high then report = (report << 1) | 1
    if bank != 0 then
      unlocked = counter == 15
      if high then counter = (counter+1)&15
      if !unlocked then position = 0
      id | (((bytes(legacyAddress) >> (position & 7)) & 1) << 1)
    else if high then
      if operation == 0x75 then lastByte = (lastByte >>> 1) | (bit << 7)
      input = (input >>> 1) | (bit << 27)
      count += 1
      0
    else
      val data = (~shift & 1) << 1
      shift = (shift >>> 1) | 128
      id | data
