package scsnes

import java.time.Clock
import java.nio.ByteBuffer
import java.nio.charset.StandardCharsets

/** Persistent cartridge state, separate from the mapper's volatile bank selects. */
final class GbMedia(val bytes: Array[Byte], val second: Boolean = false,
    val boot: Option[Array[Byte]] = None, clock: Clock = Clock.systemUTC(),
    val builtinHost: Boolean = false):
  require(bytes.length >= 32768 && bytes.length <= 8388608 && bytes.length % 16384 == 0,"GB ROM size")
  require(bytes(0x143) != 0xc0.toByte,"Game Boy Color only")
  require(boot.forall(_.length == 256),"SGB boot ROM size")
  val id = Cartridge.digest(bytes)
  val title = new String(bytes,0x134,if bytes(0x143) < 0 then 11 else 16,StandardCharsets.US_ASCII).takeWhile(_ != 0).trim
  val enhanced = bytes(0x146) == 3 && bytes(0x14b) == 0x33
  val kind = bytes(0x147) & 255
  val mapper = kind match
    case 0 | 8 | 9 => 0
    case 1 | 2 | 3 => 1
    case 5 | 6 => 2
    case 15 | 16 | 17 | 18 | 19 => 3
    case 25 | 26 | 27 | 28 | 29 | 30 => 5
    case _ => throw new IllegalArgumentException(f"GB mapper $$${kind}%02X")
  val battery = Set(3,6,9,15,16,19,27,30)(kind)
  val ram = new Array[Byte](if mapper == 2 then 512 else (bytes(0x149) & 255) match
    case 0 => 0
    case 1 => 2048
    case 2 => 8192
    case 3 => 32768
    case 4 => 131072
    case 5 => 65536
    case _ => throw new IllegalArgumentException("GB RAM size"))
  val rtc = Option.when(kind == 15 || kind == 16)(new GbRtc(clock))

final class GbRtc(clock: Clock):
  private val wrap = 512L*86400
  private var seconds = 0L
  private var last = clock.instant.getEpochSecond
  private var halt, carry = false
  var dirty = true
  private def advance(): Unit =
    val now = clock.instant.getEpochSecond
    if !halt then seconds += (now-last).max(0L)
    last = now
    if seconds >= wrap then
      seconds %= wrap
      carry = true
  def latch(): Array[Int] =
    advance()
    val days = (seconds/86400).toInt
    Array((seconds%60).toInt,(seconds/60%60).toInt,(seconds/3600%24).toInt,days & 255,
      (days >> 8) | (if halt then 64 else 0) | (if carry then 128 else 0))
  def update(index: Int,v: Int): Unit =
    val fields = latch()
    fields(index) = v
    halt = (fields(4) & 64) != 0
    carry = (fields(4) & 128) != 0
    seconds = (fields(0) & 63) + 60L*((fields(1) & 63)+60*((fields(2) & 31)+24*(fields(3)+256*(fields(4)&1))))
    dirty = true
  def snapshot(): Array[Byte] =
    advance()
    val flags = (if halt then 1 else 0) | (if carry then 2 else 0)
    ByteBuffer.allocate(17).putLong(last).putLong(seconds).put(flags.toByte).array()
  def restore(data: Array[Byte]): Unit =
    require(data.length == 17,"GB RTC size")
    val b = ByteBuffer.wrap(data)
    last = b.getLong()
    seconds = b.getLong()
    require(seconds >= 0 && seconds < wrap,"GB RTC value")
    halt = (data(16) & 1) != 0
    carry = (data(16) & 2) != 0
    dirty = false

private[scsnes] final class GbMapper(media: GbMedia):
  private val kind = media.mapper
  private val rom = media.bytes
  // MBC1M compilation boards use four 256 KiB sub-ROMs. Look for a
  // matching logo and a valid secondary header before changing A18 wiring.
  private val multi = kind == 1 && rom.length == 0x100000 && {
    val sub = 0x40000
    val checksum = (0x134 to 0x14c).foldLeft(0)((sum,i) => sum-rom(sub+i)-1) & 255
    checksum == (rom(sub+0x14d) & 255) &&
      java.util.Arrays.equals(rom,0x104,0x134,rom,sub+0x104,sub+0x134)
  }
  private val ram = media.ram
  private var enabled = kind == 0
  private var bank = 1
  private var upper, mode, previous = 0
  private var latched = media.rtc.map(_.latch()).orNull

  private def index(addr: Int): Int =
    val page = if kind == 1 && mode == 0 then 0 else upper
    (page*8192 + (addr & 8191)) & (ram.length-1)
  private def clockPort = kind == 3 && upper >= 8 && upper <= 12 && latched != null
  def read(addr: Int): Int =
    if addr < 0x8000 then
      val high = if multi then upper << 4 else if kind == 1 then upper << 5 else 0
      val page = if addr >= 0x4000 then high | (if multi then bank & 15 else bank) else if mode != 0 then high else 0
      rom((page*16384+(addr & 16383)) % rom.length) & 255
    else if !enabled then 255
    else if clockPort then latched(upper-8)
    else if ram.isEmpty || (kind == 3 && upper > 3) then 255
    else if kind == 2 then ram(index(addr)) | 240
    else ram(index(addr)) & 255
  def write(addr: Int,v: Int): Unit =
    if addr >= 0xa000 then
      if enabled then
        if clockPort then media.rtc.get.update(upper-8,v)
        else if ram.nonEmpty && (kind != 3 || upper <= 3) then
          ram(index(addr)) = (if kind == 2 then v & 15 else v).toByte
    else if kind == 2 then
      if addr < 0x4000 then
        if (addr & 256) == 0 then enabled = (v & 15) == 10
        else bank = (v & 15).max(1)
    else if kind != 0 then (addr >> 13) match
      case 0 => enabled = (v & 15) == 10
      case 1 =>
        if kind == 5 then
          if addr < 0x3000 then bank = (bank & 256) | v
          else bank = (bank & 255) | (v & 1) << 8
        else bank = (v & (if kind == 1 then 31 else 127)).max(1)
      case 2 =>
        upper = v & (if kind == 1 then 3 else if media.kind >= 28 then 7 else 15)
      case _ =>
        if kind == 1 then mode = v & 1
        if kind == 3 && previous == 0 && v == 1 then media.rtc.foreach(c => latched = c.latch())
        previous = v
