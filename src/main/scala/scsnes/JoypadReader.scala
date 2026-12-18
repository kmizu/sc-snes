package scsnes

/** $4016 and the automatic reader drive the same strobe. The serial data
  * lines are sampled half a bit before the CPU-visible shift registers move.
  * Times passed to this unit are master clocks from the start of the field.
  */
private[scsnes] final class JoypadReader(ports: Array[ControllerPort], io: Array[Int]):
  private var manual, automatic = false
  private var next = Int.MaxValue
  private var trigger = Int.MaxValue
  private var edge = 0
  private var data = 0
  private def enabled = (io(0x200)&1) != 0
  def busy: Boolean = edge != 0 && enabled
  def strobe: Boolean = manual || automatic

  def write(high: Boolean): Unit =
    if manual && !high && !automatic then latch()
    manual = high

  private def driveAutomatic(high: Boolean): Unit =
    if automatic && !high && !manual then latch()
    automatic = high

  // Called after synchronizing to the $4200 write and updating its mirror.
  // edge names the next event. Until the first sample the clock sequence
  // can resume, but once sampled an interrupted transfer is abandoned.
  def controlChanged(): Unit =
    if edge == 1 then driveAutomatic(enabled)
    else if edge >= 3 && !enabled then stop()

  private def latch(): Unit =
    ports(0).latch(io(0x201))
    ports(1).latch(io(0x201))

  def start(vblank: Int, phase: Int): Unit =
    // First 256-clock boundary at least 130 clocks into vblank.
    trigger = vblank + 130 + ((-phase-vblank-130)&255)

  def setVblank(now: Int,firstLine: Int,phase: Int): Unit =
    // The first 225 or 240 lines are all normal length, even in a
    // short NTSC field. A started transfer owns its remaining edges.
    advance(now)
    start(firstLine*1364,phase)
    if trigger <= now then trigger = Int.MaxValue

  def advance(now: Int): Unit =
    while now >= next || now >= trigger do
      if trigger < next then
        next = trigger
        trigger = Int.MaxValue
      if edge == 1 then driveAutomatic(false)
      if !enabled && edge != 1 then stop()
      else
        if edge == 0 then
          driveAutomatic(true)
          java.util.Arrays.fill(io,0x218,0x220,0)
        else if edge >= 2 then
          if (edge&1) == 0 then
            data = ports(0).read(manual,io(0x201)) | (ports(1).read(manual,io(0x201)) << 2)
          else
            shift(0x218,data)
            shift(0x21a,data >> 2)
            shift(0x21c,data >> 1)
            shift(0x21e,data >> 3)
        if edge == 33 then stop()
        else
          edge += 1
          next += 128

  private def shift(i: Int,value: Int): Unit =
    io(i+1) = ((io(i+1) << 1)&255) | (io(i) >> 7)
    io(i) = ((io(i) << 1)&255) | (value&1)

  private def stop(): Unit =
    next = Int.MaxValue
    edge = 0
