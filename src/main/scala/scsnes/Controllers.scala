package scsnes

enum DeviceKind:
  case Pad, Empty, Mouse, Multitap, Scope, Justifier

/** Both serial data lines of a controller port share a clock. The four-way
  * adapter switches clock and data together, retaining the other pair's place. */
final class ControllerPort(val pads: Array[Int], port: Int):
  import DeviceKind.*
  private var connected = Pad
  def kind: DeviceKind = connected
  def kind_=(next: DeviceKind): Unit =
    if next != connected then
      connected = next
      release()
      speed = 0
      directions = 0
      scope = 0
      lastButtons = 0
      second = false
      java.util.Arrays.fill(words,0)
  private val words = Array.fill(4)(0)
  private var dx, dy = 0L
  private var speed, scope, lastButtons, directions = 0
  // Measured SNS-016 responses: https://snes.nesdev.org/wiki/Mouse
  private val medium = Array(0,1,2,3,8,10,12,21)
  private val high = Array(0,1,4,9,12,20,24,28)
  private var second = false
  var x, y = -1
  var left, right, pause, turbo = false
  var secondTrigger, secondStart = false
  val slots = if port == 0 then Array(0,5,6,7) else Array(1,2,3,4)

  def move(horizontal: Int,vertical: Int): Unit =
    dx += horizontal
    dy += vertical

  def release(): Unit =
    left = false; right = false; pause = false
    secondTrigger = false; secondStart = false
    x = -1; y = -1
    dx = 0; dy = 0

  private def motion(n: Long,previous: Int): Int =
    if n == 0 then return previous & 128
    val mag = math.abs(n).min(63L).toInt
    val distance = speed match
      case 1 => medium(mag.min(7))
      case 2 => high(mag.min(7))
      case _ => mag
    (if n < 0 then 128 else 0) | distance

  private def onScreen = x >= 0 && x < 256 && y >= 0 && y < 239
  def beam(line: Int): Int =
    if !onScreen || line != y+1 then -1
    else if kind == Scope && (right || (left && (turbo || (lastButtons & 1) == 0))) then x+40
    else if kind == Justifier && !second then x+40
    else -1

  def latch(): Unit =
    kind match
      case Empty => words(0) = 0
      case Pad => words(0) = (pads(port) << 16) | 65535
      case Multitap =>
        var i = 0
        while i < 4 do
          words(i) = (pads(slots(i)) << 16) | 65535
          i += 1
      case Mouse =>
        val buttons = (if right then 128 else 0) | (if left then 64 else 0)
        val movement = (motion(dy,directions >> 8) << 8) | motion(dx,directions)
        directions = movement & 0x8080
        words(0) = ((buttons | (speed << 4) | 1) << 16) | movement
        dx = 0; dy = 0
      case Scope =>
        val fire = left && (turbo || (lastButtons & 1) == 0)
        val paused = pause && (lastButtons & 2) == 0
        if fire then scope = (scope & ~32) | (if turbo then 32 else 0)
        if fire || right then scope = (scope & ~2) | (if onScreen then 0 else 2)
        lastButtons = (if left then 1 else 0) | (if pause then 2 else 0)
        val bits = scope | (if fire then 128 else 0) | (if right then 64 else 0) | (if paused then 16 else 0)
        words(0) = (bits << 24) | 0xffffff
      case Justifier =>
        words(0) = 0x000e5500 | (if left then 128 else 0) | (if secondTrigger then 64 else 0) |
          (if right then 32 else 0) | (if secondStart then 16 else 0) | (if second then 0 else 8)
        second = !second

  private def shift(i: Int): Int =
    val bit = words(i) >>> 31
    words(i) = (words(i) << 1) | 1
    bit

  def read(strobe: Boolean,wrio: Int): Int =
    if kind == Empty then 0
    else if strobe then kind match
      case Mouse => speed = (speed+1)%3; 0
      case Multitap => 2
      case Pad => pads(port) >>> 15
      case _ => 0
    else if kind == Multitap then
      val pair = if (wrio & (64 << port)) != 0 then 0 else 2
      shift(pair) | (shift(pair+1) << 1)
    else shift(0)
