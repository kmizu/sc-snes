package scsnes

import java.nio.file.{Files,Path,StandardCopyOption}
import scala.util.control.NonFatal

/** SPR-BSA serial port, 2913C in 64 x 16 mode with PROTECT active.
  * Only the upper 32 words belong to writable receiver storage. */
private[scsnes] final class BsEeprom(directory: Path):
  private val file = directory.resolve("receiver.eep")
  private val words = Array.fill(64)(65535)
  private val serial = "BSA000000000"
  for (c,i) <- (serial + (serial.iterator.map(_.toInt).sum & 255).toChar).zipWithIndex do
    words(i) = c.toInt * 257
  private var writableFile = true
  try
    if Files.exists(file) then
      val bytes = scala.util.Using.resource(Files.newInputStream(file))(_.readNBytes(65))
      if bytes.length != 64 then writableFile = false
      else for i <- 0 until 32 do
        words(32+i) = ((bytes(i*2) & 255) << 8) | (bytes(i*2+1) & 255)
  catch case NonFatal(_) => writableFile = false

  private def save(): Unit =
    if !writableFile then return
    try
      Files.createDirectories(directory)
      val tmp = Files.createTempFile(directory,"receiver",".tmp")
      try
        val bytes = Array.tabulate[Byte](64)(i => (words(32+i/2) >> (if i%2 == 0 then 8 else 0)).toByte)
        Files.write(tmp,bytes)
        Files.move(tmp,file,StandardCopyOption.REPLACE_EXISTING,StandardCopyOption.ATOMIC_MOVE)
      finally Files.deleteIfExists(tmp)
    catch case NonFatal(e) => System.err.println(s"Receiver EEPROM: ${e.getMessage}")

  private var enabled = false
  private var pins, bits, command, data, busy = 0
  private var output = 128
  private def op = (command >> 6) & 3
  private def address = command & 63
  def run(clocks: Int): Unit = busy = (busy-clocks).max(0)
  def read: Int = (pins & 127) | (if busy > 0 && (pins & 64) != 0 then 0 else output)

  private def finish(): Unit =
    val special = address >> 4
    if op == 0 && bits == 9 && (special == 0 || special == 3) then enabled = special == 3
    else if enabled then
      val all = op == 0
      val erase = op == 3 || (all && special == 2)
      val write = op == 1 || (all && special == 1)
      if (all || address >= 32) && ((erase && bits == 9) || (write && bits == 25)) then
        val value = if erase then 65535 else data
        if all then java.util.Arrays.fill(words,32,64,value) else words(address) = value
        busy = 85909 // approximately 4 ms at NTSC master clock
        save()

  def write(value: Int): Unit =
    if (value & 64) == 0 then
      if bits >= 9 then finish()
      bits = 0
      command = 0
      data = 0
      output = 128
    else if busy == 0 && (pins & 1) == 0 && (value & 1) != 0 then
      val bit = (value >> 7) & 1
      if bits < 9 then
        if bits != 0 || bit != 0 then
          command = command*2 + bit
          bits += 1
          if bits == 9 && op == 2 then output = 0
      else if op == 2 then
        val index = (address + ((bits-9) >> 4)) & 63
        output = ((words(index) >> (15-((bits-9) & 15))) & 1) << 7
        bits = 9 + ((bits-8) & 1023)
      else if bits < 26 then
        data = (data << 1) | bit
        bits += 1
    pins = value
