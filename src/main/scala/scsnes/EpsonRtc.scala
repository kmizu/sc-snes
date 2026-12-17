package scsnes

import java.nio.ByteBuffer
import java.time.{Clock,DateTimeException,LocalDate,LocalDateTime}

/** Epson RTC-4513 serial nibble interface. Keep the calendar digits separately
  * because the game can disable the calendar and use them as battery RAM. */
final class EpsonRtc(var clock: Clock = Clock.systemDefaultZone()):
  private val d = new Array[Int](16)
  private var selected, command, delay, latch = 0
  private var index = -1
  private var heldTick, wrap, flag = false
  private var stamp = clock.millis()
  var dirty = false

  private def pair(i: Int,v: Int): Unit =
    val mask = if i == 6 then 3 else if i == 8 then 1 else if i == 10 then 15 else 7
    d(i) = v%10
    d(i+1) = (d(i+1) & ~mask) | (v/10)
  private def pair(i: Int,mask: Int,scale: Int): Int = d(i)+scale*(d(i+1) & mask)
  private def second = pair(0,7,10)
  private def minute = pair(2,7,10)
  private def hour =
    val h = pair(4,3,10)
    if (d(15) & 4) != 0 then h else h%12 + (if (d(5) & 4) != 0 then 12 else 0)
  private def hours(h: Int): Unit =
    if (d(15) & 4) != 0 then pair(4,h)
    else
      pair(4,(h+11)%12+1)
      if h >= 12 then d(5) |= 4

  private def setDay(date: LocalDate): Unit =
    pair(6,date.getDayOfMonth)
    pair(8,date.getMonthValue)
    pair(10,date.getYear%100)

  private def initialize(): Unit =
    val local = LocalDateTime.now(clock)
    d(1) = 8 // first power-on, no previously saved clock
    d(13) = 2
    d(14) = 1
    d(15) = 4
    pair(0,local.getSecond)
    pair(2,local.getMinute)
    hours(local.getHour)
    setDay(local.toLocalDate)
    d(12) = local.getDayOfWeek.getValue%7
  initialize()

  private def advance(seconds: Long): Unit =
    val value = seconds + second + 60*minute + 3600*hour
    pair(0,(value%60).toInt)
    pair(2,((value/60)%60).toInt)
    hours(((value/3600)%24).toInt)
    val days = value/86400
    if days > 0 then
      d(12) = ((d(12)+days)%7).toInt
      if (d(13) & 2) != 0 then
        try
          val date = LocalDate.of(2000+pair(10,15,10),pair(8,1,10),pair(6,3,10))
          setDay(date.plusDays(days))
        catch case _: DateTimeException => () // preserve incomplete date writes

  private def synchronize(): Unit =
    val now = clock.millis()
    val elapsed = now/1000 - stamp/1000
    if now > stamp && (d(15) & 3) == 0 then
      val frequency = d(14) >> 2
      def pulses(ms: Long): Long = frequency match
        case 0 => ms*64/1000
        case 1 => ms/1000
        case 2 => ms/60000
        case _ => ms/3600000
      if (d(14) & 1) == 0 && pulses(now) > pulses(stamp) then flag = true
      if (d(14) & 2) == 0 && pulses(now) == pulses(now-8) then flag = false
      if elapsed > 0 then
        if (d(13) & 1) != 0 then heldTick = true
        else
          advance(elapsed)
          if selected == 1 then wrap = true
    stamp = now

  def run(clocks: Int): Unit = if delay > 0 then delay = math.max(0,delay-clocks)

  private def next(): Int =
    val i = index
    index = (index+1) & 15
    delay = 82 // eight serial clock ticks at approximately 2.1 MHz
    i

  def read(reg: Int): Int = reg match
    case 0 => selected
    case 2 => if delay == 0 then 128 else 0
    case 1 if selected == 1 && delay == 0 && index >= 0 =>
      if command == 3 then latch
      else
        synchronize()
        val i = next()
        if i == 13 then
          val result = d(i) | (if flag then 4 else 0)
          flag = false
          result
        else if wrap && (i == 3 || i == 5 || i == 7 || i == 9 || i == 12) then d(i) | 8
        else d(i)
    case _ => 0

  def write(reg: Int,value: Int): Unit =
    val v = value & 15
    if reg == 0 then
      synchronize()
      selected = v
      delay = 0
      if selected != 1 then
        index = -1
        command = 0
        wrap = false
        d(15) &= 6
    else if reg == 1 && selected == 1 && delay == 0 then
      synchronize()
      if command == 0 then
        if v == 3 || v == 12 then
          command = v
          delay = 82
      else if index < 0 then
        index = v
        latch = v
        delay = 82
      else if command == 3 then
        val i = next()
        latch = v
        dirty = true
        i match
          case 3 | 7 | 9 | 12 => d(i) = v & 7
          case 5 => d(i) = v & (if (d(15) & 4) != 0 then 3 else 5)
          case 13 =>
            d(i) = v & 3
            if (v & 1) == 0 && heldTick then
              heldTick = false
              advance(1)
            if (v & 8) != 0 then
              val round = second >= 30
              pair(0,0)
              if round then advance(60)
          case 14 =>
            d(i) = v
            if (v & 1) != 0 then flag = false
          case 15 =>
            val h = hour
            d(i) = v
            hours(h)
            if (v & 1) != 0 then pair(0,0)
          case _ => d(i) = v

  def snapshot(): Array[Byte] =
    synchronize()
    val buffer = ByteBuffer.allocate(16)
    buffer.putLong(stamp)
    for i <- 0 until 16 by 2 do buffer.put((d(i) | (d(i+1) << 4)).toByte)
    buffer.array()

  def restore(saved: Array[Byte]): Unit =
    val buffer = ByteBuffer.wrap(saved)
    stamp = buffer.getLong()
    require(stamp >= 0 && stamp < 32503680000000L,"RTC-4513 timestamp")
    for i <- 0 until 16 by 2 do
      val value = buffer.get() & 255
      d(i) = value & 15
      d(i+1) = value >>> 4
    d(15) &= 6
    synchronize()
    dirty = false
