package scsnes

import com.sun.jna.{Library, Native, Pointer}
import java.nio.file.{Files,Path}
import java.util.prefs.Preferences
import javafx.scene.input.KeyCode

object NttKeys:
  import KeyCode.*
  private val row = Vector(DIGIT0,DIGIT1,DIGIT2,DIGIT3,DIGIT4,DIGIT5,DIGIT6,DIGIT7,DIGIT8,DIGIT9,
    K,H,PERIOD,BACK_SPACE,END)
  private val num = Vector(NUMPAD0,NUMPAD1,NUMPAD2,NUMPAD3,NUMPAD4,NUMPAD5,NUMPAD6,NUMPAD7,NUMPAD8,NUMPAD9,
    MULTIPLY,ADD,DECIMAL,SUBTRACT,DIVIDE)
  private val bits = (0 to 13).map(i => 0x8000 >> i) :+ 1
  private val bindings = (row.zip(bits) ++ num.zip(bits)).toMap
  def key(code: KeyCode): Int = bindings.getOrElse(code,0)

object Buttons:
  // Ordered exactly as shifted out of the physical SNES pad.
  val labels = Vector("B","Y","Select","Start","↑","↓","←","→","A","X","L","R")
  val keys = Vector(KeyCode.C,KeyCode.X,KeyCode.ENTER,KeyCode.SPACE,
    KeyCode.UP,KeyCode.DOWN,KeyCode.LEFT,KeyCode.RIGHT,KeyCode.V,KeyCode.D,KeyCode.A,KeyCode.S)
  def mask(index: Int): Int = if index < 0 then 0 else 0x8000 >> index
  def key(code: KeyCode): Int = mask(keys.indexOf(code))
  def clean(mask: Int): Int =
    val v = if (mask & 0xc00) == 0xc00 then mask & ~0xc00 else mask
    if (v & 0x300) == 0x300 then v & ~0x300 else v

/** SDL is used exclusively for input, including USB HID and XInput pads. */
trait Sdl extends Library:
  def SDL_SetHint(name: String,value: String): Int
  def SDL_InitSubSystem(flags: Int): Int
  def SDL_QuitSubSystem(flags: Int): Unit
  def SDL_GetError(): String
  def SDL_PumpEvents(): Unit
  def SDL_FlushEvents(first: Int,last: Int): Unit
  def SDL_JoystickUpdate(): Unit
  def SDL_NumJoysticks(): Int
  def SDL_JoystickGetDeviceInstanceID(index: Int): Int
  def SDL_JoystickOpen(index: Int): Pointer
  def SDL_JoystickName(joy: Pointer): String
  def SDL_JoystickGetAttached(joy: Pointer): Int
  def SDL_JoystickNumButtons(joy: Pointer): Int
  def SDL_JoystickNumAxes(joy: Pointer): Int
  def SDL_JoystickNumHats(joy: Pointer): Int
  def SDL_JoystickGetButton(joy: Pointer,index: Int): Byte
  def SDL_JoystickGetHat(joy: Pointer,index: Int): Byte
  def SDL_JoystickGetAxis(joy: Pointer,index: Int): Short
  def SDL_JoystickClose(joy: Pointer): Unit
  def SDL_IsGameController(index: Int): Int
  def SDL_GameControllerOpen(index: Int): Pointer
  def SDL_GameControllerGetButton(pad: Pointer,index: Int): Byte
  def SDL_GameControllerGetAxis(pad: Pointer,index: Int): Short
  def SDL_GameControllerClose(pad: Pointer): Unit

object Pads:
  def load(): Sdl =
    val jar = Path.of(getClass.getProtectionDomain.getCodeSource.getLocation.toURI)
    val root = if Files.isRegularFile(jar) then jar.getParent else Path.of("").toAbsolutePath
    val dir = sys.props.get("scsnes.native").map(Path.of(_)).getOrElse(root.resolve("native"))
    Native.load(dir.resolve("SDL2.dll").toString,classOf[Sdl])

final class Pads(val sdl: Sdl, prefs: Preferences, accept: Int => Boolean = _ => true) extends AutoCloseable:
  private val flags = 0x6200
  sdl.SDL_SetHint("SDL_JOYSTICK_ALLOW_BACKGROUND_EVENTS","1")
  if sdl.SDL_InitSubSystem(flags) != 0 then throw new IllegalStateException(sdl.SDL_GetError())
  private val slots = new Array[Device](8)
  private var scans = 0

  final class Device(val id: Int, val joy: Pointer, game: Pointer):
    val name = Option(sdl.SDL_JoystickName(joy)).getOrElse("USB")
    private val profile = prefs.node("pad-" + Integer.toHexString(name.hashCode))
    private val count = math.min(64,sdl.SDL_JoystickNumButtons(joy))
    private val axes = math.min(8,sdl.SDL_JoystickNumAxes(joy))
    private val hats = math.min(4,sdl.SDL_JoystickNumHats(joy))
    private val mapping = Array.tabulate(12)(i => profile.getInt(i.toString,-1))
    private val active = new Array[Boolean](96)
    private val padIds = Array(0,2,4,6,11,12,13,14,1,3,9,10)
    private val generic = Array(1,0,8,9,64,66,67,65,2,3,4,5)
    var mask = 0
    def raw: Set[Int] = active.indices.filter(i => active(i)).toSet
    def binding(i: Int): Int = mapping(i)
    def bind(i: Int,code: Int): Unit =
      mapping(i) = code
      profile.putInt(i.toString,code)
    def clear(): Unit = mapping.indices.foreach(i => bind(i,-1))
    private def standard(i: Int): Boolean =
      if game != null then sdl.SDL_GameControllerGetButton(game,padIds(i)) != 0 else active(generic(i))
    def poll(): Unit =
      var i = 0
      while i < count do
        active(i) = sdl.SDL_JoystickGetButton(joy,i) != 0
        i += 1
      i = 0
      while i < hats do
        val value = sdl.SDL_JoystickGetHat(joy,i)
        var j = 0
        while j < 4 do
          active(64+i*4+j) = (value & (1 << j)) != 0
          j += 1
        i += 1
      i = 0
      while i < axes do
        val v = sdl.SDL_JoystickGetAxis(joy,i)
        active(80+2*i) = v < -16000
        active(81+2*i) = v > 16000
        i += 1
      val dx = if game != null then sdl.SDL_GameControllerGetAxis(game,0).toInt else if active(80) then -32768 else if active(81) then 32767 else 0
      val dy = if game != null then sdl.SDL_GameControllerGetAxis(game,1).toInt else if active(82) then -32768 else if active(83) then 32767 else 0
      i = 0
      mask = 0
      while i < 12 do
        val code = mapping(i)
        val stick = i match
          case 4 => dy < -16000
          case 5 => dy > 16000
          case 6 => dx < -16000
          case 7 => dx > 16000
          case _ => false
        val down = if code >= 0 && code < 96 then active(code) else standard(i) || stick
        if down then mask |= Buttons.mask(i)
        i += 1
    def close(): Unit =
      if game != null then sdl.SDL_GameControllerClose(game)
      sdl.SDL_JoystickClose(joy)

  def device(port: Int): Option[Device] = Option(slots(port))
  def poll(): Unit =
    sdl.SDL_PumpEvents()
    sdl.SDL_FlushEvents(0,0xffff)
    sdl.SDL_JoystickUpdate()
    var p = 0
    while p < slots.length do
      val d = slots(p)
      if d != null && sdl.SDL_JoystickGetAttached(d.joy) == 0 then
        d.close()
        slots(p) = null
        scans = 0
      p += 1
    if scans == 0 then
      var i = 0
      while i < sdl.SDL_NumJoysticks() && slots.contains(null) do
        val id = sdl.SDL_JoystickGetDeviceInstanceID(i)
        if id >= 0 && accept(i) && !slots.exists(d => d != null && d.id == id) then
          val joy = sdl.SDL_JoystickOpen(i)
          if joy != null then
            val game = if sdl.SDL_IsGameController(i) != 0 then sdl.SDL_GameControllerOpen(i) else null
            slots(slots.indexOf(null)) = new Device(id,joy,game)
        i += 1
    scans = (scans+1)%20
    slots.foreach(d => if d != null then d.poll())

  def close(): Unit =
    slots.foreach(d => if d != null then d.close())
    sdl.SDL_QuitSubSystem(flags)
