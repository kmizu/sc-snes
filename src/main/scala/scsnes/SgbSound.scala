package scsnes

/** Sound service for the built-in host. SOU_TRN can install SPC700 code
  * or a song for the resident sequencer. This is a subset of N-SPC using
  * original BRR waveforms, not the commercial BIOS's sample library. */
private[scsnes] final class SgbSound(apu: Spc):
  private val ram = apu.ram
  private val dsp = apu.dsp
  private var native, initialized, replaced = false
  private var countdown, phase, list, repeats, transpose, percussion = 0
  private var tempo = 32
  private var master = 224
  private var paused = false
  private var off = 255
  private var on = 0
  private val effects = new Array[Int](2)
  // Operand lengths for N-SPC control instructions $E0 through $FA.
  private val operands = Array(1,1,2,3,0,1,2,1,2,1,1,3,0,1,2,3, 1,3,3,0,1,3,0,3,3,3,1)
  private val voices = Array.tabulate(8)(new Track(_))
  private def word(at: Int) = ram(at & 65535) | (ram((at+1) & 65535) << 8)
  private def volume(value: Int): Unit =
    dsp.write(0x0c,value)
    dsp.write(0x1c,value)
    dsp.write(0x6c,(dsp.reg(0x6c) & ~64) | (if value == 0 then 64 else 0))
  private def install(): Unit =
    if initialized then return
    initialized = true
    apu.startSgbDriver(-1)
    // Eight 32-sample periodic instruments. Each pair of independently
    // encoded BRR blocks loops back to its own entry in the sample directory.
    for id <- 0 until 8 do
      val start = 0x2100+18*id
      for ptr <- Seq(0x2000+4*id,0x2002+4*id) do
        ram(ptr) = start & 255
        ram(ptr+1) = start >> 8
      for i <- 0 until 32 do
        val x = math.Pi*i/16
        val wave = id match
          case 0 => math.sin(x)
          case 1 => if i < 16 then 0.7 else -0.7
          case 2 => 1-math.abs(i-16)/8.0
          case 3 => (i-15.5)/16
          case 4 => if i < 8 then 1.0 else -0.33
          case n => 0.75*math.sin(x)+0.25*math.sin((n-3)*x)
        val block = start+9*(i/16)
        if i%16 == 0 then ram(block) = if i == 0 then 0xb0 else 0xb3
        val nibble = math.round(wave*7).toInt & 15
        val pos = block+1+(i%16)/2
        ram(pos) = if i%2 == 0 then nibble << 4 else ram(pos) | nibble
    dsp.write(0x5d,0x20)
    dsp.write(0x6c,0x20)
    dsp.write(0x5c,255)
    dsp.write(0x6d,0xf0)
    dsp.write(0x0f,127)
    volume(96)

  def transfer(data: Array[Int]): Unit =
    def get(i: Int) = data(i) | (data(i+1) << 8)
    // Validate the complete block list and terminating jump before
    // committing any bytes. A single transfer has exactly 4096 bytes.
    var end = 0
    while end+4 <= data.length && get(end) != 0 do end += get(end)+4
    if end+4 > data.length || (end == 0 && get(2) == 0) then return
    var index = 0
    while index < end do
      val len = get(index)
      val dest = get(index+2)
      if dest <= 0x400 && dest+len > 0x400 then replaced = true
      for n <- 0 until len do ram((dest+n) & 65535) = data(index+4+n)
      index += 4+len
    val entry = get(end+2)
    native = entry != 0x400 || replaced
    if native then
      initialized = false
      apu.startSgbDriver(entry)
    else
      install()
      stop()

  private def stop(): Unit =
    list = 0
    off = 255
    on = 0
    paused = false
    java.util.Arrays.fill(effects,0)
    dsp.write(0x5c,off)
    volume(96)

  def command(data: Array[Int]): Unit =
    if native then
      for i <- 0 until 4 do apu.input(i) = data(i+1)
      return
    install()
    data(4) match
      case 0x80 => stop()
      case 0xf0 => paused = true; volume(0)
      case 0xf1 => paused = false; volume(96)
      case song if song >= 1 && song <= 15 =>
        stop()
        list = word(0x2b00+2*(song-1))
        phase = 255
        repeats = 0
        tempo = 32
        transpose = 0
        master = 224
        for i <- voices.indices do voices(i) = new Track(i)
      case _ => ()
    // Approximate effect A as a decaying tone and B as a sustained tone.
    for i <- 0 to 1 do
      val id = data(i+1)
      val flags = (data(3) >> (i*4)) & 15
      val v = if i == 0 then 7 else 5
      if id == 128 then
        if effects(i) != 0 then release(v)
        effects(i) = 0
      else if id != 0 && (flags >> 2) < 3 then
        effects(i) = if i == 0 then 100 else -1
        key(v,id,36+id%12+6*(flags & 3),80-24*(flags >> 2),10)
    if (data(3) & 12) == 12 then volume(0)
    else if !paused then volume(96)
    flush()

  private def flush(): Unit =
    dsp.write(0x5c,off)
    if on != 0 then dsp.write(0x4c,on)
    on = 0
  private def release(v: Int): Unit =
    off |= 1 << v
    on &= ~(1 << v)
  private def key(v: Int,instrument: Int,note: Double,level: Int,pan: Int): Unit =
    val base = v << 4
    val pitch = math.round(440*4.096*math.pow(2,(note-45)/12)).max(1).min(16383).toInt
    dsp.write(base,level*pan/20)
    dsp.write(base+1,level*(20-pan)/20)
    dsp.write(base+2,pitch & 255)
    dsp.write(base+3,pitch >> 8)
    dsp.write(base+4,instrument & 7)
    dsp.write(base+5,0)
    dsp.write(base+7,0x70)
    off &= ~(1 << v)
    on |= 1 << v

  private final class Track(i: Int):
    var pos = 0
    private var instrument, tune, shift, waitTicks, gate, repeat, pattern, back = 0
    private var pan = 10
    private var level = 200
    private var duration = 24
    private var dynamics = 0x6f
    private def next(): Int =
      val b = ram(pos & 65535)
      pos = (pos+1) & 65535
      b
    private def address() = next() | (next() << 8)
    private def reserved = (i == 7 && effects(0) != 0) || (i == 5 && effects(1) != 0)
    def start(at: Int): Unit =
      pos = at
      repeat = 0
      waitTicks = 0
      gate = 0
      if pos == 0 && !reserved then release(i)

    // A short gate applies to the last segment of a tie. Follow the
    // score without advancing the live cursor or executing DSP writes.
    private def tied: Boolean =
      var p = pos
      var count = repeat
      var target = pattern
      var ret = back
      var budget = 128
      while budget > 0 do
        budget -= 1
        val op = ram(p)
        p = (p+1) & 65535
        op match
          case 0 =>
            if count == 0 then return false
            count -= 1
            p = if count == 0 then ret else target
          case n if n < 128 =>
            if ram(p) < 128 then p = (p+1) & 65535
          case n if n < 0xe0 => return n == 0xc8
          case 0xef =>
            target = word(p)
            count = ram((p+2) & 65535)
            ret = (p+3) & 65535
            p = if count == 0 then ret else target
          case n if n <= 0xfa => p = (p+operands(n-0xe0)) & 65535
          case _ => return false
      false

    // Limit work per tick even for a score with cyclic, zero-time calls.
    def tick(): Boolean =
      if pos == 0 then return false
      if gate > 0 then
        gate -= 1
        // At a full gate the next event is due on this very tick. A
        // pattern call or return may hide a tie, so let the event decide
        // whether to keep sounding, retrigger or release the voice.
        if gate == 0 && waitTicks > 1 && !reserved && !tied then release(i)
      if waitTicks > 0 then waitTicks -= 1
      if waitTicks != 0 then return false
      var budget = 128
      while budget > 0 do
        budget -= 1
        next() match
          case 0 =>
            if repeat == 0 then return true
            repeat -= 1
            pos = if repeat == 0 then back else pattern
          case n if n < 128 =>
            duration = n
            if ram(pos) < 128 then dynamics = next()
          case n if n < 0xe0 =>
            waitTicks = duration
            gate = (duration*((dynamics >> 4)+1)/8).max(1)
            if !reserved then
              if n == 0xc9 then release(i)
              else if n != 0xc8 then
                val sample = if n >= 0xca then percussion+n-0xca else instrument
                val pitch = if n >= 0xca then 36.0 else n-128+transpose+shift+tune/256.0
                key(i,sample,pitch,level*master*((dynamics & 15)+1)/(255*32),pan)
            return false
          case 0xe0 => instrument = next()
          case 0xe1 => pan = (next() & 31).min(20)
          case 0xe2 => next(); pan = next().min(20)
          case 0xe3 | 0xeb | 0xf1 | 0xf2 | 0xf9 => next(); next(); next()
          case 0xe4 | 0xec | 0xf3 => ()
          case 0xe5 => master = next()
          case 0xe6 => next(); master = next()
          case 0xe7 => tempo = next()
          case 0xe8 => next(); tempo = next()
          case 0xe9 => transpose = next().toByte.toInt
          case 0xea => shift = next().toByte.toInt
          case 0xed => level = next()
          case 0xee => next(); level = next()
          case 0xef =>
            pattern = address()
            repeat = next()
            back = pos
            if repeat != 0 then pos = pattern
          case 0xf0 => next()
          case 0xf4 => tune = next()
          case 0xf5 =>
            dsp.write(0x4d,next())
            dsp.write(0x2c,next())
            dsp.write(0x3c,next())
          case 0xf6 => dsp.write(0x4d,0)
          case 0xf7 =>
            dsp.write(0x7d,next().min(2))
            dsp.write(0x0d,next())
            next()
            dsp.write(0x6c,0)
          case 0xf8 => next(); dsp.write(0x2c,next()); dsp.write(0x3c,next())
          case 0xfa => percussion = next()
          case _ => return true
      true

  private def phrase(): Unit =
    var remaining = 32
    while remaining > 0 do
      remaining -= 1
      val ptr = word(list)
      list = (list+2) & 65535
      if ptr == 0 then
        stop()
        return
      if ptr >= 256 then
        for i <- voices.indices do voices(i).start(word(ptr+2*i))
        return
      if repeats == 0 then repeats = ptr else repeats -= 1
      list = if repeats > 0 then word(list) else (list+2) & 65535
    stop()

  private def pulse(): Unit =
    if effects(0) > 0 then
      effects(0) -= 1
      dsp.write(0x77,effects(0))
      if effects(0) == 0 then release(7)
    if list != 0 && !paused then
      phase += tempo
      if phase >= 256 then
        phase -= 256
        if voices.forall(_.pos == 0) then phrase()
        if list != 0 && voices.exists(_.tick()) then
          phrase()
          if list != 0 then voices.foreach(_.tick())
    flush()

  def run(clocks: Int): Unit =
    if native || !initialized then apu.run(clocks)
    else
      var left = clocks
      while left > 0 do
        if countdown == 0 then
          pulse()
          countdown = 2048
        val slice = left.min(countdown)
        apu.run(slice)
        left -= slice
        countdown -= slice
