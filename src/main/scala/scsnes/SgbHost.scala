package scsnes

/** High-level command handler for our built-in SGB host only. The GB sends
  * 16-byte JOYP packets. Larger blocks arrive as tile rows on the LCD pins,
  * after scrolling, sprites and palette lookup, never by inspecting GB VRAM.
  * The 65C816 host still streams the game picture and reads the controllers. */
private[scsnes] final class SgbHost(val sound: SgbSound = null,wram: Array[Byte] = null):
  private val command = new Array[Int](7*16)
  private var length, received, destination = 0
  private var disabledIcons = 0
  def palettesEnabled: Boolean = (disabledIcons & 1) == 0
  def controlsEnabled: Boolean = (disabledIcons & 2) == 0
  private var gamePriority = false
  private var selected = SgbPalette.Game
  def playerPalette: SgbPalette = selected
  def playerPalette_=(value: SgbPalette): Unit =
    if palettesEnabled || value == SgbPalette.Game then selected = value
  private val attributes = new Array[Int](360)
  private val colors = Array.fill(4)(SgbHost.defaultColors).flatten
  private val system, files, transfer = new Array[Int](4096)
  private val characters = new Array[Int](8192)
  private val frozen = new Array[Int](2880)
  private var request, half, mask = 0
  private var capturing, border, borderDirty, blank, picture = false
  private val map = new Array[Int](928)
  private val frameColors = new Array[Int](64)

  private def word(data: Array[Int],i: Int): Int = data(i) | (data(i+1) << 8)
  private def color(data: Array[Int],i: Int): Int = word(data,i) & 32767
  private def backdrop(value: Int): Unit =
    for p <- 0 to 3 do colors(4*p) = value
  private def packed(data: Array[Int],offset: Int,i: Int): Int =
    (data(offset+(i >> 2)) >> (6-2*(i & 3))) & 3
  private def applyFile(flags: Int): Unit =
    val id = flags & 63
    if id < 45 then
      for i <- attributes.indices do attributes(i) = packed(files,id*90,i)
    if (flags & 64) != 0 then mask = 0

  private def rectangle(start: Int): Unit =
    val change = command(start) & 7
    val pal = command(start+1)
    val left = command(start+2) & 31
    val top = command(start+3) & 31
    val right = command(start+4) & 31
    val bottom = command(start+5) & 31
    for i <- attributes.indices do
      val x = i%20
      val y = i/20
      val region =
        if x < left || x > right || y < top || y > bottom then 2
        else if x > left && x < right && y > top && y < bottom then 0
        else if change == 1 then 0 else if change == 4 then 2 else 1
      if (change & (1 << region)) != 0 then attributes(i) = (pal >> (region*2)) & 3

  private def store(address: Int,src: Array[Int],from: Int,count: Int): Unit =
    if wram == null then return
    val bank = address >> 16
    val low = address & 65535
    for i <- 0 until count do
      val pos = (low+i) & 65535
      if bank == 0x7e || bank == 0x7f then wram(((bank & 1) << 16) | pos) = src(from+i).toByte
      else if (bank & 64) == 0 && pos < 0x2000 then wram(pos) = src(from+i).toByte

  def packet(data: Array[Int],link: Icd2): Unit =
    if (disabledIcons & 4) != 0 then return
    if received == 0 then
      // SGB boot header blocks are independent messages, despite their
      // low three bits resembling multi-packet command lengths.
      if data(0) >= 0xf0 then return
      length = (data(0) & 7)*16
      if length == 0 then return
    System.arraycopy(data,0,command,received,16)
    received += 16
    if received < length then return
    received = 0
    val arg = command(1)
    val code = command(0) >> 3
    // PAL_PRI itself changes no pixels. Only a complete color or attribute
    // command can reclaim the LCD window. Keep game state behind the override.
    if gamePriority && (code <= 7 || code == 0x0a || code == 0x16) then
      playerPalette = SgbPalette.Game
    code match
      case 0x19 => gamePriority = (arg & 1) != 0
      case id @ (0 | 1 | 2 | 3) =>
        val a = if id == 1 then 2 else if id == 3 then 1 else 0
        val b = if id == 0 then 1 else if id == 3 then 2 else 3
        backdrop(color(command,1))
        for n <- 1 to 3 do
          colors(4*a+n) = color(command,1+2*n)
          colors(4*b+n) = color(command,7+2*n)
      case 4 =>
        for n <- 0 until arg.min((length-2)/6) do rectangle(2+n*6)
      case 5 =>
        for n <- 0 until arg.min(length-2) do
          val v = command(2+n)
          val line = v & 31
          val pal = (v >> 5) & 3
          if v >= 128 && line < 18 then java.util.Arrays.fill(attributes,line*20,line*20+20,pal)
          else if v < 128 && line < 20 then
            for row <- 0 until 18 do attributes(row*20+line) = pal
      case 6 =>
        for i <- attributes.indices do
          val line = if (arg & 64) != 0 then i/20 else i%20
          val shift = if line < command(2) then 2 else if line > command(2) then 0 else 4
          attributes(i) = (arg >> shift) & 3
      case 7 =>
        val down = (command(5) & 1) != 0
        val x = arg.min(19)
        val y = command(2).min(17)
        val start = if down then x*18+y else y*20+x
        val count = word(command,3).min(360).min((length-6)*4)
        for n <- 0 until count do
          val pos = (start+n)%360
          attributes(if down then pos%18*20+pos/18 else pos) = packed(command,6,n)
      case 8 => if sound != null then sound.command(command)
      case 0x0a =>
        for p <- 0 until 4 do
          val off = (word(command,1+p*2) & 511)*8
          if p == 0 then backdrop(color(system,off))
          for n <- 1 to 3 do colors(p*4+n) = color(system,off+2*n)
        if (command(9) & 128) != 0 then applyFile(command(9))
        else if (command(9) & 64) != 0 then mask = 0
      case id @ (9 | 0x0b | 0x13 | 0x14 | 0x15) =>
        request = id
        half = arg & 1
        capturing = false
      case 0x0e => disabledIcons = arg & 7
      case 0x0f => store(word(command,1) | (command(3) << 16),command,5,command(4).min(11))
      case 0x10 =>
        destination = word(command,1) | (command(3) << 16)
        request = 0x10
        capturing = false
      case 0x11 => link.multiplayer(arg & 3)
      case 0x12 =>
        if wram != null then
          // The built-in 65C816 code polls the request during VBlank.
          // $B8 holds the entry address, $BB the NMI destination.
          store(0xb8,command,1,6)
          wram(0xb7) = 1
      case 0x16 => applyFile(arg)
      case 0x17 => mask = arg & 3
      case 0x18 => () // OBJ_TRN was removed before retail SGB firmware.
      case _ => ()

  def disabled(): Unit =
    blank = true
    capturing = false

  def scanline(y: Int,row: Array[Int]): Unit =
    if y == 0 then capturing = request != 0
    if y == 143 then blank = false
    if capturing && (y & 7) == 7 then
      val start = (y >> 3)*320
      System.arraycopy(row,0,transfer,start,320.min(4096-start))
      if start+320 >= 4096 then
        request match
          case 9 => if sound != null then sound.transfer(transfer)
          case 0x0b => transfer.copyToArray(system)
          case 0x10 => store(destination,transfer,0,4096)
          case 0x13 =>
            transfer.copyToArray(characters,half*4096)
            borderDirty = true
          case 0x14 =>
            for i <- map.indices do map(i) = word(transfer,i*2) & 0xdcff
            for i <- frameColors.indices do frameColors(i) = color(transfer,2048+2*i)
            border = true
            borderDirty = true
          case 0x15 => transfer.copyToArray(files)
          case _ => ()
        request = 0
        capturing = false

  /** Commit host-side settings at the field boundary after SNES VBlank DMA.
    * BG3 carries the 2bpp LCD window. Nonzero BG1 border pixels can overlap it. */
  def present(p: Ppu): Unit =
    if wram != null && wram(0xb7) != 0 then return
    if (mask == 1 || blank) && picture then
      System.arraycopy(frozen,0,p.vram,8,frozen.length)
    else if !blank && mask == 0 then
      System.arraycopy(p.vram,8,frozen,0,frozen.length)
      picture = true
    if playerPalette == SgbPalette.Game then colors.copyToArray(p.palette)
    else playerPalette.applyTo(p)
    if mask == 2 then p.palette(0) = 0
    for i <- attributes.indices do
      p.vram(0x2000+(i/20+5)*32+i%20+6) = (attributes(i) << 10) | (i+1)
    if border && borderDirty then
      borderDirty = false
      p.r(7) = 0x24
      for i <- 0 until 4096 do p.vram(0x3000+i) = word(characters,2*i)
      map.copyToArray(p.vram,0x2400)
      frameColors.copyToArray(p.palette,64)
    p.r(44) = (if border then 1 else 0) | (if mask < 2 then 4 else 0)

private[scsnes] enum SgbPalette(val shades: Array[Int]):
  case Game extends SgbPalette(SgbHost.defaultColors)
  case Gray extends SgbPalette(Array(0x7fff,0x56b5,0x294a,0))
  case Green extends SgbPalette(Array(0x33ba,0x2b10,0x1dc7,0x0ca2))
  case Amber extends SgbPalette(Array(0x43ff,0x1aff,0x0974,0x0046))

  def applyTo(p: Ppu): Unit =
    for i <- 0 until 4 do shades.copyToArray(p.palette,4*i)

private[scsnes] object SgbHost:
  val defaultColors = Array(0x739b,0x4a90,0x2d88,0x10a3)
