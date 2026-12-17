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

/** S-DSP approximation at 32 kHz. Each voice has its own BRR history,
  * pitch accumulator and ADSR/GAIN envelope. */
final class Dsp(ram: Array[Int]):
  val reg = new Array[Int](128)
  reg(0x6c) = 0xe0
  val pcm = new Array[Byte](4096)
  var samples = 0
  private val rates = Array(0,2048,1536,1280,1024,768,640,512,384,320,256,192,160,128,96,80,
    64,48,40,32,24,20,16,12,10,8,6,5,4,3,2,1)
  private var time, keyOn, echoPos, ring = 0
  private var noise = 0x4000
  private val history = Array.ofDim[Int](2,8)
  private def tick(rate: Int) = rate != 0 && time % rates(rate) == 0
  private def clamp(v: Int) = math.min(32767,math.max(-32768,v))
  private def word(addr: Int) = ram(addr & 65535) | (ram((addr+1) & 65535) << 8)
  private def signed(i: Int) = reg(i).toByte.toInt
  def write(addr: Int, value: Int): Unit =
    reg(addr) = if addr == 0x7c then 0 else value
    if addr == 0x4c then keyOn = value

  private final class Voice(n: Int):
    val base = n*16
    val bit = 1 << n
    private var addr, index, prev, older, third, fourth, frac, env, state = 0
    private var active = false
    private def directory = (reg(0x5d) << 8) + reg(base+4)*4
    private def decode(): Unit =
      val header = ram(addr)
      val packed = ram((addr+1+index/2) & 65535)
      val nibble = ((packed >> (if (index & 1) == 0 then 4 else 0)) << 28) >> 28
      val shift = header >> 4
      var sample = if shift < 13 then (nibble << shift) >> 1 else (nibble >> 3) << 11
      val o = older >> 1
      (header & 12) match
        case 4 => sample += (prev >> 1) + ((-prev) >> 5)
        case 8 => sample += prev - o + (o >> 4) + ((-3*prev) >> 6)
        case 12 => sample += prev - o + ((-13*prev) >> 7) + ((3*o) >> 4)
        case _ => ()
      fourth = third
      third = older
      older = prev
      prev = (clamp(sample) << 1).toShort.toInt
      index += 1
      if index == 16 then
        index = 0
        if (header & 1) != 0 then
          reg(0x7c) |= bit
          if (header & 2) != 0 then addr = word(directory+2) else active = false
        else addr = (addr+9) & 65535
    private def envelope(): Unit =
      val adsr = reg(base+5)
      val sustain = reg(base+6)
      val gain = reg(base+7)
      if state == 3 then env -= 8
      else if (adsr & 128) != 0 then
        if state == 0 then
          val rate = (adsr & 15)*2+1
          if tick(rate) then env += (if rate == 31 then 1024 else 32)
          if env >= 2047 then state = 1
        else
          val rate = if state == 1 then 16+((adsr >> 3) & 14) else sustain & 31
          if tick(rate) then env -= ((env+255) >> 8)
          if (env >> 8) <= (sustain >> 5) then state = 2
      else if gain < 128 then env = gain << 4
      else if tick(gain & 31) then
        (gain >> 5) match
          case 4 => env -= 32
          case 5 => env -= ((env+255) >> 8)
          case 6 => env += 32
          case 7 => env += (if env < 1536 then 32 else 8)
      env = math.min(2047,math.max(0,env))
      if env == 0 && state == 3 then active = false
    def output(last: Int): Int =
      if (reg(0x5c) & bit) != 0 then state = 3
      if (keyOn & bit) != 0 then
        active = true
        addr = word(directory)
        reg(0x7c) &= ~bit
        fourth = 0; third = 0; older = 0; prev = 0; index = 0; frac = 0; env = 0; state = 0
        decode()
      if (reg(0x6c) & 128) != 0 then active = false
      var out = 0
      if active then
        envelope()
        var pitch = reg(base+2) | ((reg(base+3) & 63) << 8)
        if n != 0 && (reg(0x2d) & bit) != 0 then pitch += (last*pitch) >> 15
        frac += math.min(pitch,16383)
        while frac >= 4096 && active do
          frac -= 4096
          decode()
        val raw = if (reg(0x3d) & bit) != 0 then (noise << 1).toShort.toInt
                  else Gaussian((frac >> 4) & 255,fourth,third,older,prev)
        out = ((raw*env) >> 11) & ~1
      reg(base+8) = if active then env >> 4 else 0
      reg(base+9) = (out >> 8) & 255
      out

  private val voices = Array.tabulate(8)(new Voice(_))
  private def mix(side: Int, dry: Int, send: Int): Unit =
    val addr = ((reg(0x6d) << 8) + echoPos + side*2) & 65535
    val hist = history(side)
    hist(ring) = word(addr).toShort.toInt >> 1
    var total, i = 0
    while i < 7 do
      total += (hist((ring+i+1) & 7)*signed(i*16+15)) >> 6
      i += 1
    val wet = clamp(total.toShort.toInt + ((hist(ring)*signed(127)) >> 6)) & ~1
    if (reg(0x6c) & 32) == 0 then
      val value = clamp(send + ((wet*signed(13)) >> 7))
      ram(addr) = value & 254
      ram(addr+1) = (value >> 8) & 255
    val sample = if (reg(0x6c) & 64) != 0 then 0 else
      clamp(((dry*signed(12+side*16)) >> 7) + ((wet*signed(44+side*16)) >> 7))
    pcm(samples*4+side*2) = sample.toByte
    pcm(samples*4+side*2+1) = (sample >> 8).toByte

  def sample(): Unit =
    if tick(reg(0x6c) & 31) then noise = (noise >> 1) | (((noise ^ (noise >> 1)) & 1) << 14)
    var l, r, el, er, last, i = 0
    while i < 8 do
      val voice = voices(i)
      last = voice.output(last)
      val left = (last*signed(i*16)) >> 7
      val right = (last*signed(i*16+1)) >> 7
      l = clamp(l+left)
      r = clamp(r+right)
      if (reg(0x4d) & (1 << i)) != 0 then
        el = clamp(el+left)
        er = clamp(er+right)
      i += 1
    keyOn = 0
    mix(0,l,el)
    mix(1,r,er)
    ring = (ring+1) & 7
    echoPos += 4
    if echoPos >= (reg(0x7d) & 15)*2048 then echoPos = 0
    samples += 1
    time = (time+1) % 30720
