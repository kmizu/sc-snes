package scsnes

import java.nio.file.{Files,Path}
import java.time.{Clock,LocalDateTime}
import java.util.Locale
import scala.util.control.NonFatal

/** Offline receiver. Each stream has a status FIFO and a data FIFO.
  * The BIOS can drain several status bytes before reading any payload. */
private[scsnes] final class BsReceiver(directory: Path,clock: Clock = Clock.systemDefaultZone()):
  private val eeprom = new BsEeprom(directory)
  private val registers = new Array[Int](6)
  registers(3) = 0x80
  private val radio = new SoundLink(directory.resolve("soundlink.wav"))
  private val alternate = new SoundLink(directory.resolve("soundlink34.wav"))
  private val decoder = new Array[Int](9)
  private var bits, word = 0
  private var serialIn = 128
  def close(): Unit =
    radio.close()
    alternate.close()
  def mix(dsp: Dsp,start: Int): Unit =
    val mute = (registers(3) & 128) != 0
    val secondary = (decoder(0) & 128) != 0
    radio.mix(dsp.pcm,start,dsp.samples,mute || secondary)
    alternate.mix(dsp.pcm,start,dsp.samples,mute || !secondary)

  private def resetSerial(): Unit =
    bits = 0
    word = 0
    serialIn = 128

  // MN88821: active-low select, sample bit 7 on rising edges of bit 0.
  private def serial(value: Int): Unit =
    if (registers(0) & 1) == 0 || (value & 64) != 0 then resetSerial()
    else if (value & 1) != 0 && (registers(5) & 1) == 0 then
      serialIn = if bits < 3 then 128 else 0
      if bits < 16 then word = word*2 + ((value >> 7) & 1)
      bits = (bits+1).min(24)
      if bits == 16 && (word >> 8) < decoder.length then
        decoder(word >> 8) = word & 255

  private val streams = Array.fill(2)(new Stream)
  private var statusPhase = 0
  private val second = 21477272
  private val interval = second/600  // estimated frame spacing, not a measured RF rate
  private def timePacket(): Array[Byte] =
    val t = LocalDateTime.now(clock)
    val bytes = new Array[Byte](22)
    bytes(4) = 16
    bytes(5) = 1
    bytes(6) = 1
    Array(t.getSecond,t.getMinute,t.getHour,1+t.getDayOfWeek.getValue%7,
      t.getDayOfMonth,t.getMonthValue,t.getYear & 255,t.getYear >> 8).map(_.toByte).copyToArray(bytes,10)
    bytes

  private final class Stream:
    private var channel, sequence, count, prefix, cursor, summary, delay = 0
    private var headers, payload, overrun = false
    private var packet = Array.emptyByteArray
    private def units = (packet.length+21)/22
    private def load(): Array[Byte] =
      if channel == 0 then return timePacket()
      def path = directory.resolve(String.format(Locale.ROOT,"BSX%04X-%d.bin",Int.box(channel),Int.box(sequence)))
      try
        if sequence != 0 && !Files.isRegularFile(path) then sequence = 0
        val p = path
        if !Files.isRegularFile(p) || Files.size(p) > 8*1024*1024 then return Array.emptyByteArray
        sequence += 1
        Files.readAllBytes(p)
      catch case NonFatal(_) => Array.emptyByteArray

    private def clear(resetTiming: Boolean = true): Unit =
      count = 0
      prefix = 0
      cursor = 0
      summary = 0
      if resetTiming then delay = 0
      overrun = false
      packet = Array.emptyByteArray

    def run(clocks: Int): Unit =
      if !headers || !payload || overrun then return
      delay -= clocks
      while delay <= 0 do
        if count == units then
          if prefix < count || cursor < count*22 then
            delay = interval
            return
          val saved = summary
          clear(resetTiming=false)
          summary = saved
          packet = load()
          if packet.isEmpty then
            delay = second
            return
        if count - prefix >= 127 || count - cursor/22 >= 127 then
          overrun = true
          summary |= 8
          return
        count += 1
        delay += (if channel == 0 then second else if count == units then second/20 else interval)

    def write(index: Int,value: Int): Unit = index match
      case 0 | 1 =>
        val changed = if index == 0 then (channel & 0x3f00) | value else (channel & 255) | ((value & 63) << 8)
        if changed != channel then
          channel = changed
          sequence = 0
          clear()
      case 3 | 4 =>
        if index == 3 then headers = value != 0 else payload = value != 0
        clear()
      case _ => ()

    def read(index: Int): Int = index match
      case 0 => channel & 255
      case 1 => channel >> 8
      case 2 => (count-prefix) | (if overrun then 128 else 0)
      case 3 if prefix < count =>
        val status = (if prefix == 0 then 0x10 else 0) | (if prefix+1 == units then 0x80 else 0)
        summary |= status
        prefix += 1
        status
      case 4 if cursor < count*22 =>
        val b = if cursor < packet.length then packet(cursor) & 255 else 0
        cursor += 1
        b
      case 5 =>
        val b = summary
        summary = 0
        b
      case _ => 0

  def run(clocks: Int): Unit =
    eeprom.run(clocks)
    // The two activity bits oscillate independently of software reads.
    // Approximate their half-period with one data-frame interval.
    if (registers(0) & 3) != 0 then statusPhase = (statusPhase+clocks) % (interval*2)
    if (registers(0) & 1) != 0 then
      streams(0).run(clocks)
      streams(1).run(clocks)
  def read(port: Int): Int =
    val i = port-0x2188
    if i < 12 then streams(i/6).read(i%6)
    else port match
      case 0x2195 => 0
      case 0x2196 => if statusPhase >= interval then 0x19 else 0x10
      case 0x2198 => eeprom.read
      case 0x2199 => (registers(5) & 127) | serialIn
      case _ => registers(i-12)
  def write(port: Int,value: Int): Unit =
    val i = port-0x2188
    if i < 12 then streams(i/6).write(i%6,value)
    else
      if port == 0x2198 then eeprom.write(value)
      if port == 0x2199 then serial(value)
      if port == 0x2194 then
        if (value & 1) == 0 then resetSerial()
        if (value & 3) == 0 then statusPhase = 0
      registers(i-12) = if port == 0x2194 then value & 15 else value
