package scsnes

enum DeviceKind:
  case Pad, Empty, Mouse, Multitap, Scope, Justifier, DualJustifier, NttKeypad, TurboFile

/** Both serial data lines of a controller port share a clock. The four-way
  * adapter switches clock and data together, retaining the other pair's place. */
final class ControllerPort(val pads: Array[Int], port: Int, displayHeight: () => Int = () => 224):
  import DeviceKind.*
  private var connected = Pad
  private[scsnes] var storage = new TurboFileTwin()
  def kind: DeviceKind = connected
  def kind_=(next: DeviceKind): Unit =
    if next != connected then
      if next == TurboFile then storage.reset()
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
  var keypad = 0
  var secondTrigger, secondStart = false
  private var aimX = 128
  private var aimY = 112
  private var away = true
  def secondX: Int = if away then -1 else aimX
  def secondY: Int = if away then -1 else aimY
  def aimSecond(mask: Int,height: Int): Unit =
    val step = if (mask & 0x4000) != 0 then 1 else 3
    def axis(positive: Int,negative: Int) =
      (if (mask & positive) != 0 then step else 0) - (if (mask & negative) != 0 then step else 0)
    aimX = (aimX+axis(0x100,0x200)).max(0).min(255)
    aimY = (aimY+axis(0x400,0x800)).max(0).min(height-1)
    away = (mask & 0x80) != 0
    secondTrigger = (mask & 0x8000) != 0
    secondStart = (mask & 0x1000) != 0
  val slots = if port == 0 then Array(0,5,6,7) else Array(1,2,3,4)

  def move(horizontal: Int,vertical: Int): Unit =
    dx += horizontal
    dy += vertical

  def release(): Unit =
    keypad = 0
    left = false; right = false; pause = false
    secondTrigger = false; secondStart = false
    away = true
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

  private def onScreen = x >= 0 && x < 256 && y >= 0 && y < displayHeight()
  def beam(line: Int): Int =
    if kind == DualJustifier && second then
      if !away && line == aimY+1 then aimX+40 else -1
    else if !onScreen || line != y+1 then -1
    else if kind == Scope && (right || (left && (turbo || (lastButtons & 1) == 0))) then x+40
    else if (kind == Justifier || kind == DualJustifier) && !second then x+40
    else -1

  def latch(wrio: Int = 255): Unit =
    kind match
      case TurboFile => storage.latch((wrio >> (6+port)) & 1)
      case Empty => words(0) = 0
      case Pad => words(0) = (pads(port) << 16) | 65535
      case NttKeypad =>
        // NDK10 reports the regular buttons, ID 0100, then fifteen keys.
        words(0) = ((pads(port) & 0xfff0) << 16) | 0x40000 | (keypad & 0xfffd)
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
      case Justifier | DualJustifier =>
        words(0) = 0x000e5500 | (if left then 128 else 0) | (if secondTrigger then 64 else 0) |
          (if right then 32 else 0) | (if secondStart then 16 else 0) | (if second then 0 else 8)
        second = !second

  private def shift(i: Int): Int =
    val bit = words(i) >>> 31
    words(i) = (words(i) << 1) | 1
    bit

  def read(strobe: Boolean,wrio: Int): Int =
    if kind == Empty then 0
    else if kind == TurboFile then storage.read(strobe,(wrio >> (6+port)) & 1)
    else if strobe then kind match
      case Mouse => speed = (speed+1)%3; 0
      case Multitap => 2
      case Pad | NttKeypad => pads(port) >>> 15
      case _ => 0
    else if kind == Multitap then
      val pair = if (wrio & (64 << port)) != 0 then 0 else 2
      shift(pair) | (shift(pair+1) << 1)
    else shift(0)
