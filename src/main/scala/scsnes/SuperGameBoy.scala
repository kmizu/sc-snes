package scsnes

import java.nio.file.{Files,Path}

private[scsnes] object SuperGameBoy:
  def load(bytes: Array[Byte],dir: Path): (Array[Byte],GbMedia) =
    val second = Files.isRegularFile(dir.resolve("SGB2.sfc"))
    val base = if second then "SGB2" else "SGB"
    val firmware = dir.resolve(base+".sfc")
    val boot = dir.resolve(base+".boot.rom")
    def binary(path: Path,sizes: Int*): Array[Byte] =
      require(sizes.contains(Files.size(path).toInt),s"$path size")
      Files.readAllBytes(path)
    val internal = !Files.isRegularFile(firmware)
    val media = new GbMedia(bytes,second,Option.when(Files.isRegularFile(boot))(binary(boot,256)),builtinHost=internal)
    val bios = if internal then SgbBios.image(media.enhanced) else binary(firmware,0x40000,0x80000,0x100000)
    (bios,media)

private[scsnes] final class SuperGameBoy(media: GbMedia,pal: Boolean,hostApu: Spc = null,hostRam: Array[Byte] = null) extends Expansion:
  private val master = if pal then 21281370 else 21477272
  private val source = if media.second then 20971520 else master
  private val rates = Array(4,5,7,9)
  private var control = 0
  private var phase = 0L
  private var block = 0
  private var entry = 0L
  private var bridge = new Icd2
  var gb = new GameBoy(media,bridge)
  private var selection = SgbPalette.Game
  private var duplicateB = false
  def palettesEnabled: Boolean = media.builtinHost && (bridge.host == null || bridge.host.palettesEnabled)
  def controlsEnabled: Boolean = media.builtinHost && (bridge.host == null || bridge.host.controlsEnabled)
  def yAsB: Boolean = duplicateB
  def yAsB_=(value: Boolean): Unit =
    if controlsEnabled then duplicateB = value
  def mapButtons(mask: Int): Int =
    if duplicateB && (mask & 0x4000) != 0 then mask | 0x8000 else mask
  def palette: SgbPalette = if bridge.host == null then selection else bridge.host.playerPalette
  def selectPalette(value: SgbPalette): Unit =
    if bridge.host != null then bridge.host.playerPalette = value
    else if media.builtinHost then selection = value
  def present(ppu: Ppu): Unit =
    if bridge.host != null then bridge.host.present(ppu)
    else if media.builtinHost && !media.enhanced then selection.applyTo(ppu)
  def audio(clocks: Int): Unit =
    if bridge.host == null then hostApu.run(clocks)
    else bridge.host.sound.run(clocks)
  def irq = false
  def readHost(addr: Int,dma: Boolean): Int =
    if (addr & 0x40e000) == 0x6000 then bridge.read(addr) else -1
  def writeHost(addr: Int,v: Int): Unit =
    if (addr & 0x40e000) == 0x6000 then
      if (addr & 0x780f) == 0x6003 then
        if v >= 128 && control < 128 then
          selection = palette
          bridge = new Icd2
          if media.builtinHost && media.enhanced && hostApu != null then bridge.host = new SgbHost(new SgbSound(hostApu),hostRam)
          if bridge.host != null then bridge.host.playerPalette = selection
          gb = new GameBoy(media,bridge)
          phase = 0
          block = if media.boot.isDefined then 6 else 0
          entry = 0
        control = v
      bridge.write(addr,v)
  def run(clocks: Int): Unit =
    if control >= 128 then
      phase += clocks.toLong*source
      val period = rates(control & 3).toLong*master
      while phase >= 4*period do
        val start = gb.clocks
        if block < 6 || start < entry then
          if block < 6 && start >= (1L+4*block)*70224 then
            val ones = bridge.header(media.bytes,block)
            // A set bit takes one fewer M-cycle to transmit. Approximate
            // the first five VBlank waits as aligned. The final packet's
            // phase is calibrated from the two Mooneye SGB DIV traces.
            if block == 5 then entry = (25L*70224 & ~65535L) + 0xd8c4 - 4*ones
            block += 1
          gb.cycle()
        else gb.cpu.step()
        phase -= (gb.clocks-start)*period
