package scsnes

import java.time.{Clock,DateTimeException,LocalDateTime,ZoneOffset}

/** Sharp S-RTC. The battery holds an offset, so time passes between sessions. */
final class Srtc(var clock: Clock = Clock.systemDefaultZone()):
  private enum Mode:
    case Read, Command, SetTime, Idle
  private var mode = Mode.Read
  private val digits = new Array[Int](13)
  private var pos = -1
  private var offset = 0L
  var dirty = false

  def restore(seconds: Long): Unit =
    require(seconds >= -100000000000L && seconds <= 100000000000L,"S-RTC offset")
    offset = seconds
    dirty = false
  def savedOffset: Long = offset

  private def now = LocalDateTime.now(clock).withNano(0)
  private def capture(): Unit =
    val time = now.plusSeconds(offset)
    def pair(i: Int,v: Int): Unit =
      digits(i) = v % 10
      digits(i+1) = v / 10
    pair(0,time.getSecond)
    pair(2,time.getMinute)
    pair(4,time.getHour)
    pair(6,time.getDayOfMonth)
    digits(8) = time.getMonthValue
    pair(9,time.getYear % 100)
    digits(11) = (time.getYear/100-10) & 15
    digits(12) = time.getDayOfWeek.getValue % 7

  def read(): Int =
    if mode != Mode.Read then 0
    else if pos < 0 then
      capture()
      pos = 0
      15
    else if pos == 13 then
      pos = -1
      15
    else
      pos += 1
      digits(pos-1)

  private def setTime(): Unit =
    def pair(i: Int) = digits(i)+10*digits(i+1)
    try
      val date = LocalDateTime.of(1000+100*digits(11)+pair(9),digits(8),pair(6),pair(4),pair(2),pair(0))
      offset = date.toEpochSecond(ZoneOffset.UTC)-now.toEpochSecond(ZoneOffset.UTC)
      dirty = true
    catch case _: DateTimeException => () // Ignore invalid or incomplete calendar fields.

  def write(value: Int): Unit = (value & 15) match
    case 13 => mode = Mode.Read; pos = -1
    case 14 => mode = Mode.Command
    case 15 => ()
    case v if mode == Mode.Command =>
      pos = 0
      if v == 4 then java.util.Arrays.fill(digits,0)
      mode = if v == 0 then Mode.SetTime else Mode.Idle
    case v if mode == Mode.SetTime =>
      digits(pos) = v
      pos += 1
      if pos == 12 then
        setTime()
        mode = Mode.Idle
    case _ => ()
