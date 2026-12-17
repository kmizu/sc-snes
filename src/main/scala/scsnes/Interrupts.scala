package scsnes

/** 5A22 interrupt comparators. Poll every fourth master clock when a match
  * is possible. Times are field-relative so the final access of an
  * instruction can already see the next line before the scheduler wraps.
  */
private[scsnes] final class Interrupts:
  private var control, horizontal, vertical = 0
  private var matchActive, inBlank, nmiFlag, irqFlag = false
  private var nmiHeld, irqHeld = false
  private var pending = false
  private var start, row, blank, shortRow, longRow = 0
  private var limit = 0
  private var next = 2
  private var length, previous = 1364

  def begin(clocks: Int,vblank: Int,short: Boolean,long: Boolean): Unit =
    limit = clocks
    start = 0
    row = 0
    blank = vblank
    shortRow = if short then 240 else -1
    longRow = if long then 311 else -1
    previous = length
    length = 1364
    next = 2

  def setVblank(firstLine: Int): Unit = blank = firstLine

  def setMode(value: Int): Unit =
    if (value & ~control & 128) != 0 && nmiFlag then pending = true
    control = value
    if (value & 48) == 0 then
      irqFlag = false
      irqHeld = false

  def setTimers(h: Int,v: Int): Unit =
    horizontal = (h & 511)*4
    vertical = v & 511

  def readNmi(): Boolean =
    val result = nmiFlag
    if !nmiHeld then nmiFlag = false
    result
  def readIrq(): Boolean =
    val result = irqFlag
    if !irqHeld then irqFlag = false
    result
  def takeNmi(): Boolean =
    val result = pending
    pending = false
    result
  def irq: Boolean = irqFlag && !irqHeld

  def advance(to: Int): Unit =
    while next <= to && next < limit do
      if next >= start+length then
        start += length
        previous = length
        row += 1
        length = if row == shortRow then 1360 else if row == longRow then 1368 else 1364
      val h = next-start
      if nmiHeld then
        nmiHeld = false
        if (control & 128) != 0 then pending = true
      // SETINI can move the boundary across the current beam position.
      // RDNMI acknowledges the flag but does not change the comparator.
      val blankNow = row >= blank
      if blankNow != inBlank then
        inBlank = blankNow
        nmiFlag = blankNow
        nmiHeld = blankNow

      // The comparator still sees the end of the preceding line at the
      // first two polls. H=0 is extended, and V resets early on line 0.
      irqHeld = false
      val mode = control & 48
      if mode != 0 then
        val v = if h >= 10 || row == 0 && h == 6 then row else row-1
        val hc = if h < 10 then previous+h-14 else h-14
        val matchH = (mode & 16) == 0 || (if horizontal == 0 then h == 10 else hc == horizontal)
        val matches = matchH && ((mode & 32) == 0 || v == vertical)
        if matches && !matchActive then
          irqHeld = true
          irqFlag = true
        matchActive = matches
      else matchActive = false
      next += 4
      if mode == 0 && !nmiHeld then
        // Skip idle polls without losing the first poll after a register write.
        val after = (to+2) & ~3
        next = (start+length+2).min(after+2)
