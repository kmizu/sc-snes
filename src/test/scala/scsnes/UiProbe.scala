package scsnes

import javafx.application.{Application,Platform}
import javafx.stage.{Stage,Window}
import javafx.scene.control.{Menu,MenuBar}
import javafx.scene.layout.BorderPane
import javafx.animation.PauseTransition
import javafx.util.Duration
import java.awt.image.BufferedImage
import javax.imageio.ImageIO
import scala.jdk.CollectionConverters.*

object UiProbe:
  @volatile var finished = false
  @volatile var problem: Throwable = null
  def main(args: Array[String]): Unit =
    val node = "sc-snes-tests/ui-"+java.util.UUID.randomUUID()
    System.setProperty("scsnes.prefs",node)
    System.setProperty("scsnes.saves","target/test-saves")
    val prefs = java.util.prefs.Preferences.userRoot().node(node)
    prefs.putBoolean("autoPause",false)
    prefs.putBoolean("mute",true)
    try Application.launch(classOf[ProbePlayer],args*)
    finally prefs.removeNode()
    if problem != null then throw problem
    require(finished,"JavaFX checks did not finish")

final class ProbePlayer extends Player:
  override def start(stage: Stage): Unit =
    super.start(stage)
    require(usbReady,"SDL controller subsystem initialization failed")
    val root = stage.getScene.getRoot.asInstanceOf[BorderPane]
    val bar = root.getTop.asInstanceOf[MenuBar]
    def click(menu: Int,item: Int): Unit = bar.getMenus.get(menu).getItems.get(item).fire()
    def portMenu(index: Int) = bar.getMenus.get(3).getItems.get(index).asInstanceOf[Menu]
    def fileMenu(index: Int) = bar.getMenus.get(0).getItems.get(index).asInstanceOf[Menu]
    def later(ms: Int)(action: => Unit): Unit =
      val delay = new PauseTransition(Duration.millis(ms))
      delay.setOnFinished(_ => Platform.runLater(() =>
        try action
        catch
          case t: Throwable =>
            UiProbe.problem = t
            Platform.exit()
      ))
      delay.play()
    def capture(window: Window,name: String): Unit =
      val img = window.getScene.snapshot(null)
      val out = new BufferedImage(img.getWidth.toInt,img.getHeight.toInt,BufferedImage.TYPE_INT_RGB)
      for y <- 0 until out.getHeight; x <- 0 until out.getWidth do out.setRGB(x,y,img.getPixelReader.getArgb(x,y))
      ImageIO.write(out,"png",new java.io.File(s"target/$name.png"))
    stage.requestFocus()
    later(500) {
      require(stage.getTitle.contains("sc-snes"))
      click(4,0)
      require(bar.getMenus.get(0).getText == "ファイル")
      require(bar.getMenus.get(0).getItems.get(3).getText.contains("スーファミターボ"))
      require(bar.getMenus.get(0).getItems.get(4).getText.contains("BSメモリーパック"))
      require(bar.getMenus.get(3).getItems.get(4).getText.contains("サテラビュー"))
      require(bar.getMenus.get(2).getItems.get(2).getText == "スーパーゲームボーイの配色")
      require(!portMenu(1).getItems.asScala.exists(_.getText.contains("Justifier")))
      portMenu(2).getItems.asScala.find(_.getText == "ターボファイルツイン").get.fire()
      val twin = portMenu(3)
      require(twin.getItems.get(6).getText == "書き込み保護")
      twin.getItems.get(4).fire()
      click(4,1)
      require(portMenu(3).getText == "Turbo File Twin")
      require(portMenu(3).getItems.get(4).asInstanceOf[javafx.scene.control.RadioMenuItem].isSelected)
      portMenu(2).getItems.get(0).fire()
      click(4,0)
      portMenu(1).getItems.asScala.find(_.getText == "NTTデータキーパッド").get.fire()
      require(bar.getMenus.get(3).getItems.asScala.exists(_.getText == "NTTデータキーパッドの操作…"))
      portMenu(2).getItems.asScala.find(_.getText == "NTTデータキーパッド").get.fire()
      require(portMenu(1).getItems.get(0).asInstanceOf[javafx.scene.control.RadioMenuItem].isSelected)
      click(4,1)
      require(bar.getMenus.get(3).getItems.asScala.exists(_.getText == "NTT Data Keypad controls…"))
      require(portMenu(2).getItems.asScala.find(_.getText == "NTT Data Keypad").get
        .asInstanceOf[javafx.scene.control.RadioMenuItem].isSelected)
      click(4,0)
      portMenu(2).getItems.asScala.find(_.getText == "Justifier（2丁）").get.fire()
      require(fileMenu(5).getText == "ROMの並び順を指定して開く")
      require(fileMenu(5).getItems.get(0).getText == "並べ替えなし…")
      require(fileMenu(5).getItems.get(2).getText == "Type 2…")
    }
    later(2450) {
      if getParameters.getRaw.size > 0 then require(stage.getTitle.contains(".sfc"))
      capture(stage,"player")
      click(4,1)
      val dual = portMenu(2).getItems.asScala.find(_.getText == "Justifier (two guns)").get
      require(dual.asInstanceOf[javafx.scene.control.RadioMenuItem].isSelected)
      portMenu(2).getItems.get(0).fire()
      click(1,0)
    }
    later(2900) {
      require(bar.getMenus.get(1).getItems.get(0).getText == "Resume")
      capture(stage,"pause")
      click(0,2)
    }
    later(3300) {
      require(stage.getTitle == "sc-snes" && bar.getMenus.get(0).getText == "File")
      require(bar.getMenus.get(0).getItems.get(3).getText.contains("Sufami Turbo"))
      require(bar.getMenus.get(0).getItems.get(4).getText.contains("BS Memory Pack"))
      require(bar.getMenus.get(3).getItems.get(4).getText.contains("Satellaview"))
      require(bar.getMenus.get(2).getItems.get(2).getText == "Super Game Boy palette")
      require(fileMenu(5).getText == "Open ROM with layout")
      require(fileMenu(5).getItems.get(3).getText == "Game Doctor 24 Mbit…")
      capture(stage,"english")
      if getParameters.getNamed.containsKey("layout") then
        val last = fileMenu(1).getItems.get(0)
        require(last.getText.endsWith("Plain"))
        last.fire()
        require(stage.getTitle.contains(".sfc"))
        require(fileMenu(1).getItems.get(0).getText.endsWith("Plain"))
        click(0,2)
      click(4,0)
    }
    later(3650) {
      capture(stage,"japanese")
      click(3,0)
    }
    later(4100) {
      val dialog = Window.getWindows.asScala.collectFirst { case w: Stage if w != stage && w.getTitle == "コントローラとキー" => w }
      require(dialog.isDefined,"Missing controller dialog")
      dialog.foreach { w =>
        capture(w,"controls")
        w.hide()
      }
      UiProbe.finished = true
      println("JavaFX menus, pause, unload and controller dialog OK")
      Platform.exit()
    }
