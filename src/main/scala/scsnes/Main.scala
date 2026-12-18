package scsnes

import java.nio.file.{Files,Path}
import java.util.{Arrays,Locale}
import java.util.prefs.Preferences
import javax.sound.sampled.{AudioFormat, AudioSystem, SourceDataLine}
import javafx.animation.AnimationTimer
import javafx.application.{Application,Platform}
import javafx.geometry.{Insets,Pos}
import javafx.scene.{Node,Scene}
import javafx.scene.control.*
import javafx.scene.canvas.Canvas
import javafx.scene.image.{ImageView,PixelFormat,WritableImage}
import javafx.scene.input.{KeyCode,KeyEvent,TransferMode}
import javafx.scene.layout.*
import javafx.stage.{FileChooser,Stage}
import scala.util.control.NonFatal
import scala.jdk.CollectionConverters.*

object Main:
  def main(args: Array[String]): Unit = Application.launch(classOf[Player],args*)

final class Sound extends AutoCloseable:
  private val format = new AudioFormat(32000f,16,2,true,false)
  private val line: SourceDataLine = AudioSystem.getSourceDataLine(format)
  line.open(format,12800)
  private val output = new PcmOutput(line)
  def ready: Boolean = output.ready
  def play(dsp: Dsp): Unit = output.submit(dsp.pcm,dsp.samples*4)
  def flush(): Unit = output.flush()
  def close(): Unit = line.close()

/** The player checks ready before running another field, so the DSP buffer
  * stays valid even if the mixer only accepts part of a field on this pulse.
  */
private[scsnes] final class PcmOutput(line: SourceDataLine):
  private val prefill = math.min(7680,line.getBufferSize) // 60 ms at 32 kHz stereo
  private var primed = 0
  private var pcm = Array.emptyByteArray
  private var offset, end = 0

  def ready: Boolean =
    if offset < end then
      val count = math.min(end-offset,line.available()) & ~3
      if count > 0 then
        val written = line.write(pcm,offset,count)
        offset += written
        if primed < prefill then
          primed += written
          if primed >= prefill then line.start()
    offset == end

  def submit(data: Array[Byte], length: Int): Unit =
    require(offset == end)
    pcm = data
    offset = 0
    end = length
    ready
    ()

  def flush(): Unit =
    line.stop()
    line.flush()
    primed = 0
    offset = 0
    end = 0

class Player extends Application:
  private val pref = Preferences.userRoot().node(sys.props.getOrElse("scsnes.prefs","sc-snes"))
  private val saves = Path.of(sys.props.getOrElse("scsnes.saves",Path.of(sys.props("user.home"),".sc-snes","saves").toString))
  private var ja = pref.get("language",Locale.getDefault.getLanguage) == "ja"
  private def tr(jp: String,en: String): String = if ja then jp else en
  private var autoPause = pref.getBoolean("autoPause",true)
  private var muted = pref.getBoolean("mute",false)
  private var square = pref.getBoolean("square",false)
  private var stage: Stage = scala.compiletime.uninitialized
  private var audio: Option[Sound] = None
  private var usb: Option[Pads] = None
  private[scsnes] def usbReady: Boolean = usb.nonEmpty
  private var current: Option[Machine] = None
  private var path: Option[Path] = None
  private var slotB: Option[Path] = None
  private var snapshot = Array.emptyByteArray
  private val twin = new TurboFileTwin(Some(saves.resolve("turbo-file-twin.sav")))
  private var twinBank = pref.getInt("twinBank",0).max(0).min(4)
  twin.select(twinBank)
  twin.protectedMode = pref.getBoolean("twinProtect",false)
  private val devices = Array.tabulate(2)(i =>
    DeviceKind.values.find(_.toString == pref.get("port"+i,"Pad")).getOrElse(DeviceKind.Pad))
  private var mousePort = -1
  private var mouseX, mouseY = 0
  private def pointer = devices.indexWhere(k => k == DeviceKind.Mouse || k == DeviceKind.Scope || k == DeviceKind.Justifier || k == DeviceKind.DualJustifier)
  private def configurePorts(): Unit =
    mousePort = -1
    heldNtt.clear()
    current.foreach { m =>
      for i <- 0 to 1 do
        m.ports(i).release()
        m.ports(i).kind = devices(i)
      m.ports(1).turbo = pref.getBoolean("scopeTurbo",false)
    }
  private def updatePointer(e: javafx.scene.input.MouseEvent): Unit =
    val i = pointer
    if i < 0 then return
    current.foreach { m =>
      val port = m.ports(i)
      val x = math.floor(e.getX*256/display.getWidth).toInt
      val y = math.floor(e.getY*m.ppu.height/display.getHeight).toInt
      if port.kind == DeviceKind.Mouse && mousePort == i then port.move(x-mouseX,y-mouseY)
      mousePort = i; mouseX = x; mouseY = y
      port.x = x; port.y = if y < m.ppu.height then y else -1
      port.left = e.isPrimaryButtonDown; port.right = e.isSecondaryButtonDown
      port.pause = e.isMiddleButtonDown
    }
  private var keys = 0
  private val heldNtt = scala.collection.mutable.Set.empty[KeyCode]
  private def clearKeys(): Unit =
    keys = 0
    heldNtt.clear()
  private var paused, modal, busy = false
  private var due, savedAt, measured = 0L
  private var frames, fps = 0
  private var mappingUpdate: () => Unit = () => ()
  private val css = getClass.getResource("/style.css").toExternalForm
  private val root = new BorderPane
  private val view = new StackPane
  private val display = new Canvas
  private var source: Option[WritableImage] = None
  private val overlay = new Label
  private val open = new Button
  private val hint = new Label
  private val state, details, inputs = new Label
  private val footer = new HBox
  private val menus = new MenuBar
  private val pauseItem = new MenuItem
  private val resetItem = new MenuItem
  private val unloadItem = new MenuItem
  private val home = new StackPane
  private val art = new ImageView(Artwork.horizon())
  private val logo = new ImageView(Artwork.title())
  private val homeControls = new VBox(24)
  private val controls = new Button
  private val lastRom = new Button
  private val actions = new HBox(14,open,controls)
  private val landing = new VBox(10,lastRom,hint)
  private def glyph(path: String): javafx.scene.shape.SVGPath =
    val icon = new javafx.scene.shape.SVGPath
    icon.setContent(path)
    icon.getStyleClass.add("glyph")
    icon
  private val timer = new AnimationTimer:
    override def handle(now: Long): Unit = pulse(now)

  private def pulse(now: Long): Unit =
    if busy then return
    busy = true
    try
      usb.foreach(_.poll())
      mappingUpdate()
      val names = (0 until 8).flatMap(i => usb.flatMap(_.device(i)).map(d => s"P${i+1}  ${d.name}"))
      inputs.setText(if usb.isEmpty then tr("USB入力なし","USB unavailable")
        else if names.isEmpty then tr("キーボード","Keyboard") else names.mkString("   "))
      val running = current.isDefined && !paused && !modal && (!autoPause || stage.isFocused) && !stage.isIconified
      overlay.setVisible(current.isDefined && !running)
      if running then
        val m = current.get
        if due == 0 || now-due > m.frameNanos*4 then due = now
        var updated = false
        while now >= due && (muted || audio.forall(_.ready)) do
          val dual = m.ports(1).kind == DeviceKind.DualJustifier
          val keypad = devices.indexOf(DeviceKind.NttKeypad)
          if keypad >= 0 then
            m.ports(keypad).keypad = if stage.isFocused then heldNtt.iterator.map(NttKeys.key).foldLeft(0)(_ | _) else 0
          val keyboardPort = if dual || keypad == 1 then 1 else 0
          for i <- m.pads.indices do
            val pad = usb.flatMap(_.device(i)).fold(0)(_.mask)
            val mask = if stage.isFocused then Buttons.clean(pad | (if i == keyboardPort then keys else 0)) else 0
            m.pads(i) = m.expansion match
              case sgb: SuperGameBoy => sgb.mapButtons(mask)
              case _ => mask
          if dual && stage.isFocused then m.ports(1).aimSecond(m.pads(1),m.ppu.height)
          m.frame()
          if !muted then audio.foreach(_.play(m.apu.dsp))
          due += m.frameNanos
          frames += 1
          updated = true
        if updated then present(m.ppu)
        if now-savedAt > 5000000000L then
          savedAt = now
          save()
        if now-measured >= 1000000000L then
          fps = math.round(frames*1e9/(now-measured)).toInt
          measured = now
          frames = 0
          refresh()
      else
        if due != 0 then audio.foreach(_.flush())
        due = 0
        frames = 0
        measured = now
    catch
      case NonFatal(e) =>
        paused = true
        refresh()
        Platform.runLater(() => problem(tr("実行中にエラーが発生したよ","Emulation error"),e))
    finally busy = false

  private def present(p: Ppu): Unit =
    val image = source.filter(img => img.getWidth == p.width && img.getHeight == p.rows).getOrElse {
      val img = new WritableImage(p.width,p.rows)
      source = Some(img)
      resize()
      img
    }
    image.getPixelWriter.setPixels(0,0,p.width,p.rows,PixelFormat.getIntArgbPreInstance,p.pixels,0,512)
    paint()

  private def paint(): Unit =
    val g = display.getGraphicsContext2D
    g.setImageSmoothing(false)
    source match
      case Some(img) =>
        g.drawImage(img,0,0,display.getWidth,display.getHeight)
        current.foreach { m =>
          val gun = m.ports(1)
          if gun.kind == DeviceKind.DualJustifier && gun.secondX >= 0 then
            val x = (gun.secondX+0.5)*display.getWidth/256
            val y = (gun.secondY+0.5)*display.getHeight/m.ppu.height
            g.save()
            def sight(color: javafx.scene.paint.Color,width: Double): Unit =
              g.setStroke(color)
              g.setLineWidth(width)
              g.strokeOval(x-7,y-7,14,14)
              g.strokeLine(x-11,y,x+11,y)
              g.strokeLine(x,y-11,x,y+11)
            sight(javafx.scene.paint.Color.BLACK,3)
            sight(javafx.scene.paint.Color.HOTPINK,1.5)
            g.restore()
        }
      case None => g.clearRect(0,0,display.getWidth,display.getHeight)

  private def resize(): Unit =
    val w = view.getWidth
    val h = view.getHeight
    if w < 1 || h < 1 then return
    art.setFitWidth(w)
    art.setFitHeight(h)
    logo.setFitWidth(math.min(476,math.min(w*0.58,h*0.87)))
    homeControls.setTranslateY(-h*0.16-math.max(0,510-h)*0.19)
    homeControls.setSpacing(if h < 460 then 14 else 26)
    lastRom.setMaxWidth(math.min(440,w-60))
    StackPane.setMargin(landing,new Insets(0,0,math.min(30,h*0.04),0))
    val ratio = if square then 256.0/current.fold(224)(_.ppu.height) else 4.0/3
    display.setWidth(math.floor(math.min(w,h*ratio)))
    display.setHeight(math.floor(math.min(h,w/ratio)))
    display.relocate(math.floor((w-display.getWidth)/2),math.floor((h-display.getHeight)/2))
    paint()

  private def save(): Unit = current.foreach { m =>
    twin.save()
    if m.cart.pack.exists(_.needsSave) || (m.cart.battery && (!Arrays.equals(m.cart.ram,snapshot) || m.cart.clockDirty)) then
      m.cart.save(saves)
      snapshot = m.cart.ram.clone()
  }

  private def suspend(body: => Unit): Unit =
    val was = modal
    modal = true
    clearKeys()
    try body
    finally
      modal = was
      due = 0

  private def alert(kind: Alert.AlertType,heading: String,body: String): Unit = suspend {
    val box = new Alert(kind)
    box.initOwner(stage)
    box.setTitle("sc-snes")
    box.setHeaderText(heading)
    box.setContentText(body)
    box.getDialogPane.getStylesheets.add(css)
    box.getDialogPane.setPrefWidth(455)
    box.getDialogPane.lookupButton(ButtonType.OK).asInstanceOf[Button].setText("OK")
    box.showAndWait()
  }
  private def problem(heading: String,e: Throwable): Unit =
    e.printStackTrace()
    alert(Alert.AlertType.ERROR,heading,Option(e.getMessage).getOrElse(e.getClass.getSimpleName))

  private def orderName(order: RomLayout): String = order match
    case RomLayout.Plain => tr("並べ替えなし","Plain")
    case RomLayout.Type1 => "Type 1"
    case RomLayout.Type2 => "Type 2"
    case RomLayout.GD24 => "Game Doctor 24 Mbit"
    case RomLayout.Auto => tr("自動判定","Auto")

  private def choose(pair: Boolean = false,pack: Boolean = false,order: RomLayout = RomLayout.Auto): Unit = suspend {
    val fc = new FileChooser
    fc.setTitle(
      if pack then tr("BS-X本体または対応ゲームを開く","Open BS-X base or compatible game")
      else if pair then tr("スーファミターボ  ·  スロットA","Sufami Turbo  ·  Slot A")
      else if order != RomLayout.Auto then tr("ROMを開く","Open ROM") + "  ·  " + orderName(order)
      else tr("ROMを開く","Open ROM"))
    val suffixes = Seq("*.sfc","*.smc","*.fig","*.swc","*.1","*.zip") ++
      (if order == RomLayout.Auto then Seq("*.st","*.bs","*.gb","*.sgb","BS-X.bin") else Seq.empty)
    fc.getExtensionFilters.add(new FileChooser.ExtensionFilter("SNES ROM",suffixes*))
    val dir = Path.of(pref.get("dir",sys.props("user.home")))
    if Files.isDirectory(dir) then fc.setInitialDirectory(dir.toFile)
    Option(fc.showOpenDialog(stage)).foreach { f =>
      if pair || pack then
        fc.setTitle(if pack then tr("メモリーパックを開く","Open BS Memory Pack")
                    else tr("スーファミターボ  ·  スロットB","Sufami Turbo  ·  Slot B"))
        fc.setInitialDirectory(f.getParentFile)
        Option(fc.showOpenDialog(stage)).foreach(b => load(f.toPath,Some(b.toPath)))
      else load(f.toPath,order=order)
    }
  }

  private def load(file: Path,second: Option[Path] = None,order: RomLayout = RomLayout.Auto): Unit =
    try
      val cart = second.fold(Cartridge.load(file,order))(b => Cartridge.pair(file,b))
      if !cart.supported && (cart.necBoard.nonEmpty || cart.st018) then
        val name = if cart.st018 then "st018" else cart.necBoard.get.file
        val folder = NecFirmware.home
        alert(Alert.AlertType.WARNING,tr("チップ用ファームウェアが必要","Cartridge firmware required"),
          tr(s"${cart.hardware} のファームウェアを $folder に置いて、もう一度ROMを開いてな。",
             s"Place your ${cart.hardware} firmware in $folder and reopen the ROM.") +
          s"\n\n$name.rom\n$name.program.rom + $name.data.rom")
        return
      if !cart.supported then
        alert(Alert.AlertType.WARNING,tr("未対応のカートリッジ","Unsupported expansion hardware"),
          tr("このROMのカートリッジ形式にはまだ対応していないため、起動できないよ。","This ROM may require a cartridge expansion chip and was not started.") +
          f"\n${cart.title}   ·   ${cart.mapping}   ·   $$FFD6 = ${cart.chip}%02X")
        return
      save()
      cart.restore(saves)
      val machine = configuredMachine(cart)
      current.foreach(_.closeReceiver())
      current = Some(machine)
      snapshot = cart.ram.clone()
      path = Some(file.toAbsolutePath)
      slotB = second
      val entry = (path.get.toString,second.fold("")(_.toAbsolutePath.toString),order)
      val recent = (entry +: history.filterNot(e => e._1 == entry._1 && e._2 == entry._2)).take(6)
      recent.zipWithIndex.foreach { case ((a,b,format),i) =>
        pref.put("recent"+i,a)
        pref.put("recentB"+i,b)
        pref.put("recentLayout"+i,format.toString)
      }
      pref.put("dir",path.get.getParent.toString)
      startGame()
    catch
      case e: RomLayout.InvalidSize =>
        val size = e.layout match
          case RomLayout.GD24 => "3 MiB"
          case RomLayout.Type2 => tr("1 MiBの倍数","a multiple of 1 MiB")
          case _ => tr("64 KiBの倍数","a multiple of 64 KiB")
        alert(Alert.AlertType.WARNING,tr("ROMのサイズが合わないよ","Incompatible ROM size"),
          tr(s"${orderName(order)} はヘッダを除いて $size のROMに対応してるで。",
            s"${orderName(order)} requires $size excluding the copier header."))
      case e: RomFiles.MissingPart =>
        alert(Alert.AlertType.WARNING,tr("分割ROMが揃っていないよ","Missing ROM part"),
          tr("同じフォルダに次のファイルが必要やで。","Place this part in the same folder as the first part.") + s"\n\n${e.name}")
      case e: BsMedia.MissingBios =>
        alert(Alert.AlertType.WARNING,tr("BS-XのBIOSが必要","BS-X BIOS required"),
          tr("手元の1 MiBのBS-X BIOSを次の場所に置いて、もう一度開いてな。","Place your 1 MiB BS-X BIOS here and reopen the pack.") + s"\n\n${e.path}")
      case e: SufamiTurbo.MissingBios =>
        alert(Alert.AlertType.WARNING,tr("スーファミターボのBIOSが必要","Sufami Turbo BIOS required"),
          tr("手元の256 KiBのBIOSを次の場所に置いて、もう一度開いてな。","Place your 256 KiB BIOS here and reopen the ROM.") + s"\n\n${e.path}")
      case NonFatal(e) => problem(tr("ROMやセーブデータを読み書きできなかったよ","Could not open ROM or access save data"),e)

  private def startGame(): Unit =
    current.foreach(_.connectReceiver(pref.getBoolean("bsReceiver",false)))
    configurePorts()
    if audio.isEmpty then
      try audio = Some(new Sound)
      catch case NonFatal(e) => e.printStackTrace()
    audio.foreach(_.flush())
    source = None
    paint()
    clearKeys()
    paused = false
    frames = 0; fps = 0; measured = 0; due = 0
    buildMenus()
    refresh()
    view.requestFocus()

  private def configuredMachine(cart: Cartridge): Machine =
    val machine = new Machine(cart)
    machine.ports.foreach(_.storage = twin)
    machine.expansion match
      case d: Dsp1 => d.legacyDistance = pref.getBoolean("dsp1Old."+cart.id,false)
      case _ => ()
    machine

  private def reset(): Unit = current.foreach { old =>
    val machine = configuredMachine(old.cart)
    old.closeReceiver()
    current = Some(machine)
    startGame()
  }
  private def unload(): Unit =
    try
      save()
      current.foreach(_.closeReceiver())
      current = None
      path = None
      slotB = None
      source = None
      paint()
      audio.foreach(_.flush())
      stage.setFullScreen(false)
      buildMenus()
      refresh()
    catch case NonFatal(e) => problem(tr("セーブに失敗したよ","Save failed"),e)

  private def pause(): Unit = if current.nonEmpty then
    paused = !paused
    clearKeys()
    refresh()
  private def toggleMute(): Unit =
    muted = !muted
    pref.putBoolean("mute",muted)
    audio.foreach(_.flush())
    refresh()

  private def history = (0 until 6).map { i =>
    val format = RomLayout.named(pref.get("recentLayout"+i,"")).getOrElse(RomLayout.Auto)
    (pref.get("recent"+i,""),pref.get("recentB"+i,""),format)
  }.filter(_._1.nonEmpty)
  private def item(text: String,shortcut: String = "")(action: => Unit): MenuItem =
    val m = new MenuItem(text)
    if shortcut.nonEmpty then m.setAccelerator(javafx.scene.input.KeyCombination.valueOf(shortcut))
    m.setOnAction(_ => action)
    m
  private def buildMenus(): Unit =
    menus.getMenus.asScala.foreach(_.getItems.clear())
    val file = new Menu(tr("ファイル","File"))
    val recent = new Menu(tr("最近開いたROM","Recent ROMs"))
    lastRom.setVisible(history.nonEmpty)
    lastRom.setManaged(history.nonEmpty)
    lastRom.setOnAction(null)
    history.headOption.foreach { (entry,b,format) =>
      val f = Path.of(entry)
      val second = Option.when(b.nonEmpty)(Path.of(b))
      val name = f.getFileName.toString + second.fold("")(s => " + "+s.getFileName)
      lastRom.setText(tr("前回のROM   ·   ","Last ROM   ·   ")+name)
      lastRom.setTooltip(new Tooltip(name))
      lastRom.setOnAction(_ => load(f,second,format))
    }
    history.foreach { (entry,b,format) =>
      val f = Path.of(entry)
      val second = Option.when(b.nonEmpty)(Path.of(b))
      val suffix = if format == RomLayout.Auto then "" else "  ·  "+orderName(format)
      val it = item(f.getFileName.toString + second.fold("")(s => " + "+s.getFileName) + suffix) { load(f,second,format) }
      it.setMnemonicParsing(false)
      recent.getItems.add(it)
    }
    recent.setDisable(history.isEmpty)
    val formats = new Menu(tr("ROMの並び順を指定して開く","Open ROM with layout"))
    for order <- RomLayout.values if order != RomLayout.Auto do
      formats.getItems.add(item(orderName(order)+"…")(choose(order=order)))
    unloadItem.setText(tr("ROMを閉じる","Close ROM"))
    unloadItem.setOnAction(_ => unload())
    file.getItems.addAll(item(tr("ROMを開く…","Open ROM…"),"Ctrl+O")(choose()),recent,unloadItem,
      item(tr("スーファミターボを2本開く…","Open Sufami Turbo pair…"))(choose(true)),
      item(tr("ゲームとBSメモリーパックを開く…","Open game with BS Memory Pack…"))(choose(pack=true)),formats,
      new SeparatorMenuItem,item(tr("終了","Quit"),"Ctrl+Q")(stage.close()))
    val game = new Menu(tr("ゲーム","Game"))
    pauseItem.setOnAction(_ => pause())
    pauseItem.setAccelerator(javafx.scene.input.KeyCombination.valueOf("P"))
    resetItem.setText(tr("リセット","Reset"))
    resetItem.setAccelerator(javafx.scene.input.KeyCombination.valueOf("Ctrl+R"))
    resetItem.setOnAction(_ => reset())
    val sound = new CheckMenuItem(tr("ミュート","Mute"))
    sound.setSelected(muted)
    sound.setAccelerator(javafx.scene.input.KeyCombination.valueOf("Ctrl+M"))
    sound.setOnAction(_ => toggleMute())
    val focus = new CheckMenuItem(tr("ウィンドウを離れたら一時停止","Pause in background"))
    focus.setSelected(autoPause)
    focus.setOnAction { _ =>
      autoPause = focus.isSelected
      pref.putBoolean("autoPause",autoPause)
    }
    game.getItems.addAll(pauseItem,resetItem,sound,focus)
    current.foreach { m =>
      m.expansion match
        case d: Dsp1 =>
          val legacy = new CheckMenuItem(tr("DSP-1 / 1A の距離計算","DSP-1 / 1A distance calculation"))
          legacy.setSelected(d.legacyDistance)
          legacy.setOnAction { _ =>
            d.legacyDistance = legacy.isSelected
            pref.putBoolean("dsp1Old."+m.cart.id,d.legacyDistance)
          }
          game.getItems.add(legacy)
        case _ => ()
    }
    val screen = new Menu(tr("表示","View"))
    val pixel = new CheckMenuItem(tr("正方形ピクセル","Square pixels"))
    pixel.setSelected(square)
    pixel.setOnAction { _ =>
      square = pixel.isSelected
      pref.putBoolean("square",square)
      resize()
    }
    screen.getItems.addAll(item(tr("全画面","Full screen"),"F11")(stage.setFullScreen(!stage.isFullScreen)),pixel)
    def builtinSgb = current.filter(_.cart.gb.exists(_.builtinHost)).map(_.expansion.asInstanceOf[SuperGameBoy])
    val palettes = new Menu(tr("スーパーゲームボーイの配色","Super Game Boy palette"))
    screen.getItems.add(palettes)
    screen.setOnShowing { _ =>
      palettes.getItems.clear()
      val adapter = builtinSgb
      palettes.setVisible(adapter.nonEmpty)
      adapter.foreach { sgb =>
        val group = new ToggleGroup
        for choice <- SgbPalette.values do
          val label = choice match
            case SgbPalette.Game => tr("ゲーム指定","Game colors")
            case SgbPalette.Gray => tr("グレースケール","Grayscale")
            case SgbPalette.Green => tr("グリーン","Green")
            case SgbPalette.Amber => tr("アンバー","Amber")
          val entry = new RadioMenuItem(label)
          entry.setToggleGroup(group)
          entry.setSelected(sgb.palette == choice)
          entry.setDisable(choice != SgbPalette.Game && !sgb.palettesEnabled)
          entry.setOnAction(_ => sgb.selectPalette(choice))
          palettes.getItems.add(entry)
      }
    }
    val input = new Menu(tr("入力","Input"))
    input.getItems.add(item(tr("コントローラとキー…","Controllers and keys…"),"Ctrl+I")(configure()))
    def deviceName(k: DeviceKind): String = k match
      case DeviceKind.Pad => tr("標準パッド","Gamepad")
      case DeviceKind.NttKeypad => tr("NTTデータキーパッド","NTT Data Keypad")
      case DeviceKind.TurboFile => tr("ターボファイルツイン","Turbo File Twin")
      case DeviceKind.Empty => tr("未接続","Disconnected")
      case DeviceKind.Mouse => tr("スーパーファミコンマウス","SNES Mouse")
      case DeviceKind.Multitap => tr("マルチタップ","Multitap")
      case DeviceKind.Scope => tr("スーパースコープ","Super Scope")
      case DeviceKind.Justifier => "Justifier"
      case DeviceKind.DualJustifier => tr("Justifier（2丁）","Justifier (two guns)")
    for i <- devices.indices do
      val menu = new Menu(tr("ポート ","Port ")+(i+1))
      val group = new ToggleGroup
      for k <- DeviceKind.values if i == 1 || (k != DeviceKind.Scope && k != DeviceKind.Justifier && k != DeviceKind.DualJustifier) do
        val entry = new RadioMenuItem(deviceName(k))
        entry.setToggleGroup(group)
        entry.setSelected(k == devices(i))
        entry.setOnAction { _ =>
          devices(i) = k
          if (k == DeviceKind.NttKeypad || k == DeviceKind.TurboFile) && devices(1-i) == k then devices(1-i) = DeviceKind.Pad
          val pointing = Set(DeviceKind.Mouse,DeviceKind.Scope,DeviceKind.Justifier,DeviceKind.DualJustifier)
          if pointing(k) && pointing(devices(1-i)) then devices(1-i) = DeviceKind.Pad
          for j <- devices.indices do pref.put("port"+j,devices(j).toString)
          configurePorts()
          buildMenus()
        }
        menu.getItems.add(entry)
      input.getItems.add(menu)
    if devices.contains(DeviceKind.TurboFile) then
      val bankMenu = new Menu(deviceName(DeviceKind.TurboFile))
      val banks = new ToggleGroup
      for index <- 0 to 4 do
        val entry = new RadioMenuItem(if index == 0 then "STF (128 KiB)" else s"TFII $index (8 KiB)")
        entry.setToggleGroup(banks)
        entry.setSelected(index == twinBank)
        entry.setOnAction { _ =>
          twin.select(index)
          twinBank = index
          pref.putInt("twinBank",index)
        }
        bankMenu.getItems.add(entry)
      val protect = new CheckMenuItem(tr("書き込み保護","Write protect"))
      protect.setSelected(twin.protectedMode)
      protect.setOnAction { _ =>
        twin.protectedMode = protect.isSelected
        pref.putBoolean("twinProtect",protect.isSelected)
      }
      bankMenu.getItems.addAll(new SeparatorMenuItem,protect)
      input.getItems.add(bankMenu)
    if devices.contains(DeviceKind.NttKeypad) then
      input.getItems.add(item(tr("NTTデータキーパッドの操作…","NTT Data Keypad controls…")) {
        alert(Alert.AlertType.INFORMATION,deviceName(DeviceKind.NttKeypad),
          tr("数字 0〜9、K で *、H で #、ピリオドで小数点、Backspace でクリア、End で通信終了。\nテンキーでは *、+、小数点、−、/ が同じ順に対応。Num Lock をオンにしてね。",
             "Use 0–9, K for *, H for #, period for decimal, Backspace for clear and End to end communication.\nWith Num Lock on, the equivalent keypad keys are *, +, decimal, − and /."))
      })
    val turbo = new CheckMenuItem(tr("スーパースコープ連射","Super Scope turbo"))
    turbo.setSelected(pref.getBoolean("scopeTurbo",false))
    turbo.setDisable(devices(1) != DeviceKind.Scope)
    turbo.setOnAction { _ =>
      pref.putBoolean("scopeTurbo",turbo.isSelected)
      current.foreach(_.ports(1).turbo = turbo.isSelected)
    }
    input.getItems.add(turbo)
    val receiver = new CheckMenuItem(tr("サテラビュー受信機を接続","Connect Satellaview receiver"))
    val attached = current.exists(_.cart.bs.nonEmpty)
    receiver.setSelected(attached || pref.getBoolean("bsReceiver",false))
    receiver.setDisable(attached)
    receiver.setOnAction { _ =>
      pref.putBoolean("bsReceiver",receiver.isSelected)
      current.foreach(_.connectReceiver(receiver.isSelected))
    }
    input.getItems.add(receiver)
    val duplicate = new CheckMenuItem(tr("スーパーゲームボーイで Y も B として使う","Super Game Boy: also use Y as B"))
    duplicate.setOnAction(_ => builtinSgb.foreach(_.yAsB = duplicate.isSelected))
    input.getItems.add(duplicate)
    input.setOnShowing { _ =>
      val adapter = builtinSgb
      duplicate.setVisible(adapter.nonEmpty)
      duplicate.setSelected(adapter.exists(_.yAsB))
      duplicate.setDisable(!adapter.exists(_.controlsEnabled))
    }
    val locale = new Menu(tr("言語","Language"))
    def language(japanese: Boolean): Unit =
      ja = japanese
      pref.put("language",if ja then "ja" else "en")
      buildMenus()
      refresh()
    locale.getItems.addAll(item("日本語")(language(true)),item("English")(language(false)))
    val help = new Menu(tr("ヘルプ","Help"))
    help.getItems.add(item(tr("sc-snes について","About sc-snes")){
      alert(Alert.AlertType.INFORMATION,"sc-snes   1.0",tr(
        "Scala 3 製のスーパーファミコンエミュレータ\n\nROMを画面にドロップして開始。ゲーム内のセーブデータは自動で保存するよ。\n\n保存先\n",
        "SNES emulator written in Scala 3\n\nDrop a ROM to play. Battery-backed game saves are stored automatically in\n\n") +
        saves + "\n\nJavaFX  ·  SDL2  ·  JNA")
    })
    menus.getMenus.setAll(file,game,screen,input,locale,help)
  private def refresh(): Unit =
    val idle = current.isEmpty
    home.setVisible(idle)
    display.setVisible(!idle)
    pauseItem.setDisable(idle)
    resetItem.setDisable(idle)
    unloadItem.setDisable(idle)
    pauseItem.setText(if paused then tr("再開","Resume") else tr("一時停止","Pause"))
    overlay.setText(tr("一時停止","Paused") + (if paused then tr("    P で再開","    P to resume") else ""))
    open.setText(tr("ROMを開く","Open ROM"))
    controls.setText(tr("コントローラとキー","Controls"))
    hint.setText(tr("ここにROMをドロップ、または Ctrl + O で開く","Drop a ROM here or press Ctrl + O"))
    state.setText(if idle then tr("●  待機中","●  Ready") else if paused || (autoPause && !stage.isFocused) then tr("Ⅱ  一時停止","Ⅱ  Paused") else tr("●  実行中","●  Playing"))
    val pair = slotB.fold("")(b => " + "+b.getFileName)
    stage.setTitle(path.fold("sc-snes")(f => s"${f.getFileName}$pair   —   sc-snes"))
    details.setText(current.fold("") { m =>
      val region = if m.cart.pal then "PAL" else "NTSC"
      val sound = if muted then tr("  ·  ミュート","  ·  Muted") else if audio.isEmpty then tr("  ·  音声出力なし","  ·  No audio") else ""
      s"${m.cart.hardware}  ·  $region  ·  $fps fps$sound"
    })
    stage.setFullScreenExitHint(tr("Esc で全画面を終了","Press Esc to leave full screen"))

  private def configure(): Unit = suspend {
    val dialog = new Dialog[ButtonType]
    dialog.initOwner(stage)
    dialog.setTitle(tr("コントローラとキー","Controllers and keys"))
    val pane = dialog.getDialogPane
    pane.getStylesheets.add(css)
    pane.getButtonTypes.add(ButtonType.CLOSE)
    pane.lookupButton(ButtonType.CLOSE).asInstanceOf[Button].setText(tr("閉じる","Close"))
    val grid = new GridPane
    grid.setHgap(22); grid.setVgap(5)
    grid.setMinWidth(Region.USE_PREF_SIZE)
    grid.setAlignment(Pos.CENTER)
    val deviceNames = new Label
    val note = new Label(tr("割り当てを変えるには、表のボタンを選んでパッドのキーを押してね。","Choose a cell, then press a button or move a stick on that pad."))
    note.getStyleClass.add("hint")
    note.setWrapText(true)
    deviceNames.setWrapText(true)
    val players = if devices(0) == DeviceKind.Multitap then 8 else if devices(1) == DeviceKind.Multitap then 5 else 2
    (Seq("SNES",tr("キー  ·  1P","Keys  ·  P1")) ++ (1 to players).map(i => s"USB  ${i}P")).zipWithIndex.foreach { (s,i) =>
      val title = new Label(s)
      title.getStyleClass.add("pad-title")
      grid.add(title,i,0)
    }
    var listen = -1
    var held = Set.empty[Int]
    val cells = Array.tabulate(players,12) { (port,i) =>
      if port == 0 then
        grid.add(new Label(Buttons.labels(i)),0,i+1)
        val key = new Label(Buttons.keys(i).getName)
        key.getStyleClass.add("keycap")
        grid.add(key,1,i+1)
      val button = new Button
      button.getStyleClass.add("pad-button")
      button.setOnAction { _ =>
        val id = port*12+i
        listen = if listen == id then -1 else id
        held = usb.flatMap(_.device(port)).fold(Set.empty[Int])(_.raw)
      }
      grid.add(button,2+port,i+1)
      button
    }
    val clear = new Button(tr("初期設定に戻す","Reset mappings"))
    clear.setOnAction { _ =>
      listen = -1
      for port <- 0 until players do usb.flatMap(_.device(port)).foreach(_.clear())
    }
    mappingUpdate = () =>
      deviceNames.setText(inputs.getText)
      for port <- 0 until players do
        val pad = usb.flatMap(_.device(port))
        if listen >= 0 && listen/12 == port then
          pad match
            case None => listen = -1
            case Some(d) =>
              val pressed = d.raw
              (pressed -- held).headOption.foreach { code =>
                d.bind(listen%12,code)
                listen = -1
              }
              held = pressed
        for i <- 0 until 12 do
          val cell = cells(port)(i)
          cell.setDisable(pad.isEmpty)
          val code = pad.fold(-1)(_.binding(i))
          val active = pad.exists(d => (d.mask & Buttons.mask(i)) != 0)
          if active != cell.getStyleClass.contains("active") then
            if active then cell.getStyleClass.add("active") else cell.getStyleClass.remove("active")
          cell.setText(if pad.isEmpty then "—" else if listen == port*12+i then "…" else
            if code < 0 then tr("自動","Auto") else if code < 64 then s"B$code"
            else if code < 80 then "H"+(code-64) else "Axis "+((code-80)/2)+(if code%2 == 0 then "−" else "+"))
    mappingUpdate()
    val content = new VBox(12,deviceNames,grid,note,clear)
    content.setPadding(new Insets(12))
    val scroll = new ScrollPane(content)
    scroll.setFitToWidth(true)
    // Before CSS runs, the controls have no skins and report zero preferred width.
    val bounds = javafx.stage.Screen.getScreensForRectangle(stage.getX,stage.getY,stage.getWidth,stage.getHeight)
      .asScala.headOption.getOrElse(javafx.stage.Screen.getPrimary).getVisualBounds
    scroll.setPrefViewportWidth(math.min(490+120*(players-2),bounds.getWidth-100))
    scroll.setPrefViewportHeight(math.min(620,bounds.getHeight-150))
    pane.setContent(scroll)
    try dialog.showAndWait()
    finally mappingUpdate = () => ()
  }

  override def start(window: Stage): Unit =
    stage = window
    try usb = Some(new Pads(Pads.load(),pref))
    catch
      case e: LinkageError => e.printStackTrace()
      case NonFatal(e) => e.printStackTrace()
    Seq(16,32,48,64,128,256).foreach(n => stage.getIcons.add(Artwork.icon(n)))
    open.getStyleClass.add("open")
    open.setOnAction(_ => choose())
    hint.getStyleClass.add("drop")
    art.setSmooth(false); logo.setSmooth(false); logo.setPreserveRatio(true)
    art.setManaged(false)
    open.setGraphic(glyph("M1 4 H8 L11 7 H21 V10 H5 L2 19 H1 Z M6 11 H23 L20 20 H3 Z"))
    controls.setGraphic(glyph("M4 4 H18 L21 7 L23 17 L21 20 H18 L14 16 H8 L4 20 H1 L0 17 L1 8 Z M6 8 V10 H4 V12 H6 V14 H8 V12 H10 V10 H8 V8 Z M14 11 V13 H16 V11 Z M17 8 V10 H19 V8 Z"))
    controls.setOnAction(_ => configure())
    controls.getStyleClass.add("controls")
    lastRom.getStyleClass.add("recent")
    lastRom.setMnemonicParsing(false)
    lastRom.setGraphic(glyph("M1 2 L11 9 L1 16 Z"))
    landing.setAlignment(Pos.CENTER)
    landing.setMaxSize(Region.USE_PREF_SIZE,Region.USE_PREF_SIZE)
    StackPane.setAlignment(landing,Pos.BOTTOM_CENTER)
    actions.setAlignment(Pos.CENTER)
    homeControls.getChildren.addAll(logo,actions)
    homeControls.setAlignment(Pos.CENTER)
    home.getChildren.addAll(art,homeControls,landing)
    display.setManaged(false)
    overlay.setGraphic(glyph("M2 1 H7 V19 H2 Z M12 1 H17 V19 H12 Z"))
    overlay.getStyleClass.add("pause")
    overlay.setVisible(false)
    view.setStyle("-fx-background-color: black;")
    view.setMinSize(0,0)
    view.getChildren.addAll(display,home,overlay)
    view.widthProperty.addListener((_,_,_) => resize())
    view.heightProperty.addListener((_,_,_) => resize())
    display.setOnMouseMoved(updatePointer)
    display.setOnMousePressed(updatePointer)
    display.setOnMouseReleased(updatePointer)
    display.setOnMouseDragged(updatePointer)
    display.setOnMouseExited { _ =>
      mousePort = -1
      if pointer >= 0 then current.foreach(m => m.ports(pointer).x = -1)
    }
    view.setOnMouseClicked(e => if pointer < 0 && e.getClickCount == 2 && current.isDefined then stage.setFullScreen(!stage.isFullScreen))
    state.getStyleClass.add("state")
    val space = new Region
    HBox.setHgrow(space,Priority.ALWAYS)
    inputs.setMaxWidth(320)
    footer.getStyleClass.add("chrome")
    footer.getChildren.addAll(state,details,space,inputs)
    root.setTop(menus); root.setCenter(view); root.setBottom(footer)
    val scene = new Scene(root,900,678)
    scene.getStylesheets.add(css)
    scene.setOnDragOver(e => if e.getDragboard.hasFiles then e.acceptTransferModes(TransferMode.COPY))
    scene.setOnDragDropped { e =>
      val files = e.getDragboard.getFiles
      e.setDropCompleted(!files.isEmpty)
      if !files.isEmpty then Platform.runLater(() => load(files.get(0).toPath))
    }
    scene.addEventFilter(KeyEvent.KEY_PRESSED, e =>
      val bit = Buttons.key(e.getCode)
      val ntt = devices.contains(DeviceKind.NttKeypad) && NttKeys.key(e.getCode) != 0
      if current.isDefined && (bit != 0 || ntt) && !e.isControlDown && !e.isAltDown && !menus.getMenus.asScala.exists(_.isShowing) then
        if ntt then heldNtt += e.getCode
        keys |= bit
        e.consume()
    )
    scene.addEventFilter(KeyEvent.KEY_RELEASED,e => {
      keys &= ~Buttons.key(e.getCode)
      heldNtt -= e.getCode
    })
    stage.focusedProperty.addListener { (_,_,_) =>
      clearKeys()
      configurePorts()
      refresh()
    }
    stage.fullScreenProperty.addListener { (_,_,full) =>
      for node <- Seq[Node](menus,footer) do
        node.setVisible(!full)
        node.setManaged(!full)
    }
    stage.setMinWidth(640); stage.setMinHeight(492)
    stage.setScene(scene)
    buildMenus()
    refresh()
    stage.show()
    timer.start()
    val args = getParameters.getUnnamed.asScala
    val order = RomLayout.named(getParameters.getNamed.getOrDefault("layout","Auto"))
    if order.isEmpty || (order.get != RomLayout.Auto && args.size != 1) then
      alert(Alert.AlertType.WARNING,tr("ROMの並び順を確認してな","Invalid ROM layout or number of files"),
        "sc-snes.exe --layout=plain|type1|type2|gd24 game.sfc")
    else args.headOption.foreach(s => load(Path.of(s),args.lift(1).map(b => Path.of(b)),order.get))

  override def stop(): Unit =
    timer.stop()
    try save()
    catch case NonFatal(e) => problem(tr("セーブに失敗したよ","Save failed"),e)
    finally
      current.foreach(_.closeReceiver())
      usb.foreach(_.close())
      audio.foreach(_.close())
