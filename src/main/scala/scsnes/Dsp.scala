package scsnes

/** Four BRR samples share a fractional phase. The windowed sinc reproduces
  * the 512 measured S-DSP coefficients after normalizing each phase. */
private[scsnes] object Gaussian:
  private val table =
    val curve = Array.tabulate(512) { i =>
      val distance = 511.5-i
      val angle = math.Pi*distance/1023
      val window = 0.42 + 0.5*math.cos(2*angle) + 0.08*math.cos(4*angle)
      window*math.sin(math.Pi*distance/800)/distance
    }
    Array.tabulate(512) { i =>
      val j = i & 255
      val scale = curve(j)+curve(255-j)+curve(256+j)+curve(511-j)
      math.round(2048*curve(i)/scale).toInt
    }

  def coefficient(i: Int): Int = table(i)
  def apply(phase: Int,a: Int,b: Int,c: Int,d: Int): Int =
    val partial = ((a*table(255-phase)) >> 11) + ((b*table(511-phase)) >> 11) +
      ((c*table(256+phase)) >> 11)
    // Wrap after three taps, saturate only after the last addition.
    val result = partial.toShort.toInt + ((d*table(phase)) >> 11)
    math.max(-32768,math.min(32767,result)) & ~1

/** S-DSP running 32 bus phases per stereo sample. Each voice has its own BRR history,
  * pitch accumulator and ADSR/GAIN envelope. */
final class Dsp(ram: Array[Int]):
  val reg = new Array[Int](128)
  reg(0x6c) = 0xe0
  val pcm = new Array[Byte](4096)
  var samples = 0
  private val rates = Array(0,2048,1536,1280,1024,768,640,512,384,320,256,192,160,128,96,80,
    64,48,40,32,24,20,16,12,10,8,6,5,4,3,2,1)
  // Phase 30 decrements before testing the envelope rates. The first
  // key latch coincides with an even counter (zero), then every other sample.
  private var time = 1
  private var keyOn, echoPos, echoBase, echoLength, ring = 0
  private var noise = 0x4000
  private val history = Array.ofDim[Int](2,8)
  private val offsets = Array.tabulate(32) { index =>
    if index >= 30 || index%3 == 1 then 0 else if index%3 == 2 then 1040 else 536
  }
  private def tick(rate: Int) = rate != 0 && (time+offsets(rate)) % rates(rate) == 0
  private def clamp(v: Int) = math.min(32767,math.max(-32768,v))
  private def word(addr: Int) = ram(addr & 65535) | (ram((addr+1) & 65535) << 8)
  private def signed(i: Int) = reg(i).toByte.toInt
  private var pending, keyOff, pitchMask, noiseMask, echoMask, directory, src, entry, output = 0
  private var sampleKeys = false
  private var endLatch, envLatch, outLatch = 0
  private val dry, send, wet = new Array[Int](2)
  def write(addr: Int, value: Int): Unit =
    // blargg spc_dsp6: clear both the visible byte and any pending
    // voice flags immediately, including during the echo phases.
    reg(addr) = if addr == 0x7c then 0 else value
    if addr == 0x4c then pending = value
    if addr == 0x7c then endLatch = 0
    if (addr & 15) == 8 then envLatch = value
    if (addr & 15) == 9 then outLatch = value

  private final class Voice(n: Int):
    val base = n*16
    val bit = 1 << n
    // The decoder fills a four-sample group while interpolation consumes
    // an older group. Cursor points to the oldest of three buffered groups.
    private val decoded = new Array[Int](12)
    private var cursor, addr, index, frac, env, proposal, delay = 0
    private var state = 3
    private var header, first, adsr, pitch, nextAddr, level = 0
    private var looped = false
    private def decode(): Unit =
      val data = (first << 8) | ram((addr+index+2)&65535)
      var prev = decoded((cursor+11)%12)
      var older = decoded((cursor+10)%12)
      var i = 0
      while i < 4 do
        val nibble = (data << (16+4*i)) >> 28
        val shift = header >> 4
        var sample = if shift < 13 then (nibble << shift) >> 1 else (nibble >> 3) << 11
        val o = older >> 1
        (header & 12) match
          case 4 => sample += (prev >> 1) + ((-prev) >> 5)
          case 8 => sample += prev - o + (o >> 4) + ((-3*prev) >> 6)
          case 12 => sample += prev - o + ((-13*prev) >> 7) + ((3*o) >> 4)
          case _ => ()
        older = prev
        prev = (clamp(sample) << 1).toShort.toInt
        decoded(cursor+i) = prev
        i += 1
      cursor = (cursor+4)%12
      index += 2
      if index == 8 then
        index = 0
        looped = (header & 1) != 0
        addr = if looped then nextAddr else (addr+9)&65535

    // Gain and ADSR share the same level and state machine. Each sample
    // computes a proposed level; the rate divider gates only its commit.
    private def envelope(): Unit =
      if state == 3 then
        env = (env-8).max(0)
        return
      val auto = (adsr & 128) != 0
      val setting = reg(base+(if auto then 6 else 7))
      var rate = setting & 31
      val held = proposal
      def decay = env - ((env+255) >> 8)
      proposal =
        if auto && state == 0 then
          rate = 2*(adsr & 15)+1
          env + (if rate == 31 then 1024 else 32)
        else if auto then
          if state == 1 then rate = 16+((adsr >> 3)&14)
          decay
        else if setting < 128 then
          rate = 31
          setting << 4
        else (setting >> 5) match
          case 4 => env-32
          case 5 => decay
          case 6 => env+32
          case 7 => env + (if held < 0 || held >= 1536 then 8 else 32)
      if state == 1 && (proposal >> 8) == (setting >> 5) then state = 2
      if state == 0 && (proposal < 0 || proposal > 2047) then state = 1
      if tick(rate) then env = proposal.max(0).min(2047)

    def source(): Unit =
      entry = directory*256 + src*4
      src = reg(base+4)

    def parameters(): Unit =
      nextAddr = word(entry + (if delay != 0 then 0 else 2))
      pitch = reg(base+2)
      adsr = reg(base+5)

    def pitchHigh(): Unit = pitch |= (reg(base+3) & 63) << 8
    def fetch(): Unit =
      header = ram(addr)
      first = ram((addr+index+1)&65535)

    def generate(): Unit =
      if (pitchMask & bit) != 0 then pitch += ((output >> 5)*pitch) >> 10
      if delay > 0 then
        if delay == 5 then
          addr = nextAddr
          index = 0
          cursor = 0
          header = 0
        env = 0
        proposal = 0
        delay -= 1
        frac = if delay >= 1 && delay <= 3 then 0x4000 else 0
        pitch = 0
      val pos = cursor+(frac >> 12)
      val raw =
        if (noiseMask & bit) != 0 then (noise << 1).toShort.toInt
        else if env == 0 then 0
        else Gaussian((frac >> 4)&255,decoded(pos%12),decoded((pos+1)%12),decoded((pos+2)%12),decoded((pos+3)%12))
      level = env >> 4
      output = ((raw*env) >> 11) & ~1
      if (reg(0x6c)&128) != 0 || (header&3) == 1 then
        state = 3
        env = 0
      if sampleKeys then
        if (keyOff & bit) != 0 then state = 3
        if (keyOn & bit) != 0 then
          state = 0
          delay = 5
      if delay == 0 then envelope()

    def channel(side: Int): Unit =
      if side == 0 then
        looped = false
        if frac >= 0x4000 then decode()
        frac = ((frac & 0x3fff)+pitch).min(0x7fff)
      else
        if looped then endLatch |= bit
        if delay == 5 then endLatch &= ~bit
      val sample = (output*signed(base+side)) >> 7
      dry(side) = clamp(dry(side)+sample)
      if (echoMask & bit) != 0 then send(side) = clamp(send(side)+sample)

    def latch(): Unit =
      reg(0x7c) = endLatch
      envLatch = level

  private val voices = Array.tabulate(8)(new Voice(_))
  private var phase, echoAddr, left, right = 0
  private var inhibit = true
  private def filter(from: Int,until: Int): Unit =
    var i = from
    while i < until do
      val factor = signed(i*16+15)
      val j = (ring+i+1)&7
      var side = 0
      while side < 2 do
        val tap = (history(side)(j)*factor) >> 6
        wet(side) = if i == 7 then clamp(wet(side).toShort.toInt+tap.toShort.toInt)& ~1 else wet(side)+tap
        side += 1
      i += 1
  private def mixed(side: Int): Int =
    val main = ((dry(side)*signed(12+side*16)) >> 7).toShort.toInt
    val echo = ((wet(side)*signed(44+side*16)) >> 7).toShort.toInt
    clamp(main+echo)
  private def feedback(side: Int): Unit =
    if !inhibit then
      val addr = (echoAddr+side*2) & 65535
      ram(addr) = send(side)&254
      ram(addr+1) = (send(side) >> 8)&255
    send(side) = 0
  private def finish(): Unit =
    val j = samples*4
    pcm(j) = left.toByte
    pcm(j+1) = (left >> 8).toByte
    pcm(j+2) = right.toByte
    pcm(j+3) = (right >> 8).toByte
    samples += 1

  // Eight voices enter a shared pipeline three clocks apart. Voice zero
  // straddles the echo stages so its pitch and BRR reads are separated.
  private def clock(): Unit =
    if phase < 21 then
      val i = phase/3
      phase%3 match
        case 0 =>
          if i > 0 then reg(16*i-7) = outLatch
          voices(i).channel(1)
          voices(i+1).parameters()
        case 1 =>
          if i > 0 then reg(16*i-8) = envLatch
          outLatch = (output >> 8)&255
          val v = voices(i+1)
          v.pitchHigh()
          v.fetch()
          v.generate()
        case 2 =>
          voices(i).latch()
          voices(i+1).channel(0)
          voices((i+3)&7).source()
    else phase match
      case 21 =>
        reg(0x69) = outLatch
        voices(7).channel(1)
        voices(0).parameters()
      case 22 =>
        reg(0x68) = envLatch
        outLatch = (output >> 8)&255
        voices(0).pitchHigh()
        echoAddr = (echoBase+echoPos)&65535
        history(0)(ring) = word(echoAddr).toShort.toInt >> 1
        wet(0) = 0
        wet(1) = 0
        filter(0,1)
      case 23 =>
        voices(7).latch()
        filter(1,3)
        history(1)(ring) = word(echoAddr+2).toShort.toInt >> 1
      case 24 =>
        reg(0x79) = outLatch
        filter(3,6)
      case 25 =>
        reg(0x78) = envLatch
        voices(0).fetch()
        filter(6,8)
        ring = (ring+1)&7
      case 26 =>
        left = mixed(0)
        var side = 0
        while side < 2 do
          send(side) = clamp(send(side)+((wet(side)*signed(13)) >> 7).toShort.toInt)
          side += 1
      case 27 =>
        right = mixed(1)
        dry(0) = 0
        dry(1) = 0
        if (reg(0x6c)&64) != 0 then
          left = 0
          right = 0
        pitchMask = reg(0x2d)&254
      case 28 =>
        noiseMask = reg(0x3d)
        echoMask = reg(0x4d)
        directory = reg(0x5d)
        inhibit = (reg(0x6c)&32) != 0
      case 29 =>
        sampleKeys = !sampleKeys
        if sampleKeys then pending &= ~keyOn
        echoBase = reg(0x6d) << 8
        if echoPos == 0 then echoLength = (reg(0x7d)&15)*2048
        echoPos += 4
        if echoPos >= echoLength then echoPos = 0
        feedback(0)
        inhibit = (reg(0x6c)&32) != 0
      case 30 =>
        if sampleKeys then
          keyOn = pending
          keyOff = reg(0x5c)
        time = if time == 0 then 30719 else time-1
        if tick(reg(0x6c)&31) then noise = (noise >> 1) | (((noise ^ (noise >> 1)) & 1) << 14)
        voices(0).generate()
        feedback(1)
      case 31 =>
        voices(0).channel(0)
        voices(2).source()
        finish()
    phase = (phase+1)&31

  def advance(clocks: Int): Unit =
    var remaining = clocks
    while remaining > 0 do
      clock()
      remaining -= 1

  def sample(): Unit = advance(32)
