package scsnes

/** DMG scanline renderer. ICD2 sees the two LCD data pins after palette lookup. */
private[scsnes] final class GbLcd(mem: Array[Int], link: Icd2):
  private var line, dot, windowY = 0
  private var trigger, stat = false
  private val objects = new Array[Int](10)
  private val pixels = new Array[Int](160)
  private val bg = new Array[Int](160)
  private var mode = 0
  private var transferEnd = 252
  private var compare = false
  private def control = mem(0xff40)
  private def on = control >= 128
  private def nextLine = dot == 452 && line < 144
  def vramFree = mode != 3 && !(mode == 2 && dot == 76)
  def vramWritable = mode != 3
  def oamFree = mode < 2 && !nextLine
  def oamWritable = mode < 2 || (mode == 2 && dot == 76)
  private def status(): Unit =
    if on then compare = !nextLine && mem(0xff44) == mem(0xff45)
    val flags = mem(0xff41) & 0x78
    mem(0xff41) = flags | 128 | mode | (if compare then 4 else 0)
    if on then
      val irqMode = if nextLine then 2 else if mode == 3 && dot+4 >= transferEnd then 0 else mode
      val signal = (compare && (flags & 64) != 0) ||
        (irqMode < 3 && (flags & (8 << irqMode)) != 0)
      if signal && !stat then mem(0xff0f) |= 2
      stat = signal
  def write(a: Int,v: Int): Unit =
    if a == 0xff40 && ((control ^ v) & 128) != 0 then
      dot = 0
      line = 0
      mem(0xff44) = 0
      mode = 0
      windowY = 0
      trigger = false
      if v < 128 then link.blank()
    mem(a) = v
    status()
  def cycle(): Unit =
    if on then
      dot += 4
      if nextLine then
        mem(0xff44) = line+1
        if line == 143 then mem(0xff0f) |= 1
        status()
      else if dot == 456 then
        dot = 0
        line += 1
        if line == 154 then
          line = 0
          windowY = 0
          trigger = false
        mem(0xff44) = line
        mode = if line >= 144 then 1 else 2
        status()
      else if line == 153 && dot == 4 then
        mem(0xff44) = 0
        status()
      else if line < 144 then
        if dot == 4 && line == mem(0xff4a) then trigger = true
        if dot == 80 then
          mode = 3
          transferEnd = 252 + transferDelay()
          status()
        if dot == transferEnd-4 then status()
        if dot == transferEnd then
          render()
          mode = 0
          status()

  // Mode 3 stalls for fine scroll and the window. Each selected object
  // needs six fetch dots. The first in a tile also waits for the BG fetcher.
  private def transferDelay(): Int =
    val fine = mem(0xff43) & 7
    var dots = (fine+3) & ~3
    if (control & 33) == 33 && trigger && mem(0xff4b) < 167 then dots += 6
    if (control & 2) != 0 then
      val height = if (control & 4) == 0 then 8 else 16
      var obj = 0xfe00
      var count, seen = 0
      while obj < 0xfea0 && count < 10 do
        val y = line+16-mem(obj)
        if y >= 0 && y < height then
          count += 1
          val x = mem(obj+1)
          if x < 168 then
            val tile = 1 << ((x+fine) >> 3)
            dots += 6
            if (seen & tile) == 0 then dots += (5-((x+fine) & 7)).max(0)
            seen |= tile
        obj += 4
    dots & ~3

  private def pixel(address: Int,x: Int): Int =
    ((mem(address) >> x) & 1) | (((mem(address+1) >> x) & 1) << 1)
  private def render(): Unit =
    val c = control
    val wx = mem(0xff4b)-7
    val window = (c & 33) == 33 && trigger && wx < 160
    var x = 0
    while x < 160 do
      var color = 0
      if (c & 1) != 0 then
        val win = window && x >= wx
        val u = if win then x-wx else (mem(0xff43)+x) & 255
        val v = if win then windowY else (mem(0xff42)+line) & 255
        val map = if (c & (if win then 64 else 8)) == 0 then 0x9800 else 0x9c00
        val tile = mem(map+(v >> 3)*32+(u >> 3))
        val addr = if (c & 16) != 0 then 0x8000+tile*16 else 0x9000+tile.toByte*16
        color = pixel(addr+(v & 7)*2,7-(u & 7))
      bg(x) = color
      pixels(x) = if (c & 1) == 0 then 0 else (mem(0xff47) >> (color*2)) & 3
      x += 1
    if window then windowY += 1
    if (c & 2) != 0 then
      val height = if (c & 4) != 0 then 16 else 8
      var obj = 0xfe00
      var count = 0
      // The first ten intersecting sprites win selection, then smaller X wins priority.
      while obj < 0xfea0 && count < 10 do
        val dy = line+16-mem(obj)
        if dy >= 0 && dy < height then
          var i = count
          while i > 0 && mem(objects(i-1)+1) > mem(obj+1) do
            objects(i) = objects(i-1)
            i -= 1
          objects(i) = obj
          count += 1
        obj += 4
      while count > 0 do
        count -= 1
        obj = objects(count)
        val left = mem(obj+1)-8
        val attr = mem(obj+3)
        val y = line+16-mem(obj)
        val row = if (attr & 64) == 0 then y else height-1-y
        val addr = 0x8000+(mem(obj+2) & (if height == 16 then 254 else 255))*16+row*2
        x = left.max(0)
        while x < (left+8).min(160) do
          val color = pixel(addr,if (attr & 32) == 0 then 7-(x-left) else x-left)
          if color != 0 then
            val behind = attr >= 128 && bg(x) != 0
            val palette = if behind then 0xff47 else 0xff48+((attr >> 4) & 1)
            pixels(x) = (mem(palette) >> (2*(if behind then bg(x) else color))) & 3
          x += 1
    link.scanline(line,pixels)
