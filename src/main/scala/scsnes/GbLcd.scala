package scsnes

/** DMG scanline renderer. ICD2 sees the two LCD data pins after palette lookup. */
private[scsnes] final class GbLcd(mem: Array[Int], link: Icd2):
  private var line, dot, windowY = 0
  private var trigger, stat = false
  private val objects = new Array[Int](10)
  private val pixels = new Array[Int](160)
  private val bg = new Array[Int](160)
  private var mode = 2
  private def control = mem(0xff40)
  private def on = control >= 128
  def vramFree = mode != 3
  def oamFree = mode < 2
  private def status(): Unit =
    val compare = mem(0xff44) == mem(0xff45)
    val flags = mem(0xff41) & 0x78
    mem(0xff41) = flags | 128 | mode | (if compare then 4 else 0)
    val signal = on && ((compare && (flags & 64) != 0) ||
      (mode < 3 && (flags & (8 << mode)) != 0))
    if signal && !stat then mem(0xff0f) |= 2
    stat = signal
  def write(a: Int,v: Int): Unit =
    if a == 0xff40 && ((control ^ v) & 128) != 0 then
      dot = 0
      line = 0
      mem(0xff44) = 0
      mode = if v >= 128 then 2 else 0
      windowY = 0
      trigger = false
      if v < 128 then link.blank()
    mem(a) = v
    status()
  def cycle(): Unit =
    if on then
      dot += 4
      if dot == 456 then
        dot = 0
        line += 1
        if line == 154 then
          line = 0
          windowY = 0
          trigger = false
        mem(0xff44) = line
        if line == 144 then mem(0xff0f) |= 1
        mode = if line >= 144 then 1 else 2
        status()
      else if line == 153 && dot == 4 then
        mem(0xff44) = 0
        status()
      else if line < 144 then
        if dot == 4 && line == mem(0xff4a) then trigger = true
        if dot == 80 then
          mode = 3
          status()
        if dot == 252 then
          render()
          mode = 0
          status()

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
