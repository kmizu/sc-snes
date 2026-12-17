package scsnes

/** Command-level DSP-1. Math is evaluated analytically, not via NEC firmware.
  * Words on the serial data port are little endian, angles wrap at 65536.
  * Camera geometry uses signed Q15 products and normalized exponents. */
final class Dsp1(cart: Cartridge) extends Expansion:
  var legacyDistance = false
  private val in = new Array[Int](7)
  private val out = new Array[Int](4)
  private var command = -1
  private var received, needed, pos, bytes, scan = 0
  private val matrices = Array.ofDim[Int](3,9)
  private var centerX, centerY, sinA, cosA, sinZ, offset = 0
  private var plane, targetSecant, rasterSecant = (0,0)
  private val limits = Array(14516,14519,14522,14526,14528,14532,14535,14538,
    14542,14544,14548,14551,14554,14557,14560,14564)
  private def q(a: Int,b: Int): Int = (a*b) >> 15
  // Quantize the coarse phase once. The low byte is a tangent displacement
  // in Q15, using the rational approximation 355/113 for pi.
  private val wave = Array.tabulate(193)(i =>
    (32768*StrictMath.sin(i*math.Pi/128)).toInt.max(-32767).min(32767))
  private def fine(a: Int): Int = (a & 255)*355/113
  private def sine(angle: Int): Int =
    val a = math.abs(angle)
    val i = a >> 8
    val v = (wave(i)+q(fine(a),wave(i+64))).min(32767)
    if angle < 0 then -v else v
  private def cosine(angle: Int): Int =
    if angle == -32768 then return -32768
    val a = math.abs(angle)
    val i = a >> 8
    val v = wave(i+64)-q(fine(a),wave(i))
    if v < -32768 then -32767 else v
  private def dataPort(addr: Int): Int =
    val b = (addr >> 16) & 127
    val a = addr & 65535
    if cart.mapping != Mapping.LoROM then
      if b < 32 && a >= 0x6000 && a < 0x8000 then (a >> 12) & 1 else -1
    else if cart.rom.length <= 0x100000 then
      if b >= 0x20 && b <= 0x3f && a >= 0x8000 then (a >> 14) & 1 else -1
    else if b >= 0x60 && b <= 0x6f && a < 0x8000 then a >> 14 else -1
  def irq = false
  def run(clocks: Int): Unit = ()
  def readHost(addr: Int,dma: Boolean): Int = dataPort(addr) match
    case 1 => if command < 0 then 0x84 else if ((pos+received) & 1) == 0 then 0x80 else 0x90
    case 0 =>
      if bytes == 0 then 128
      else
        val word = if command == 31 then dataWord(pos/2) else out(pos/2)
        val result = (word >> (8*(pos & 1))) & 255
        pos += 1
        if pos == bytes then
          if command == 10 then raster()
          else reset()
        result
    case _ => -1
  def writeHost(addr: Int,v: Int): Unit =
    if dataPort(addr) == 0 then
      if command < 0 then start(v)
      else if bytes > 0 then
        // CPU writes in place of output reads terminate the raster stream.
        if v == 128 || pos+1 >= bytes then reset() else pos += 1
      else
        if (received & 1) == 0 then in(received/2) = v
        else in(received/2) = (in(received/2) | (v << 8)).toShort.toInt
        received += 1
        if received == needed then execute()
    else
      val i = cart.ramIndex(addr >> 16,addr & 65535)
      if i >= 0 then cart.ram(i) = v.toByte

  private def reset(): Unit =
    command = -1; bytes = 0; pos = 0; received = 0
  private def start(op: Int): Unit =
    command = op match
      case 0x12 | 0x22 | 0x32 => 2
      case 0x16 | 0x26 | 0x36 => 6
      case 0x1a | 0x2a | 0x3a => 10
      case 0x1e | 0x2e | 0x3e => 14
      case 0x30 => 16
      case 0x24 => 4
      case 0x34 => 20
      case 0x2c => 12
      case 0x3c => 28
      case 0x31 | 0x35 | 0x05 => 1
      case 0x15 | 0x25 => op-4
      case 0x09 | 0x19 | 0x29 => op+4
      case 0x39 | 0x3d => 13
      case 0x33 => 3
      case 0x3b => 11
      case 0x17 | 0x37 | 0x3f => 31
      case 0x07 => 15
      case 0x27 => 47
      case _ => op
    needed = 2*(command match
      case 10 | 15 | 31 | 47 => 1
      case 0 | 4 | 14 | 16 | 32 => 2
      case 3 | 6 | 8 | 11 | 12 | 13 | 19 | 27 | 29 | 35 | 40 | 43 | 45 => 3
      case 1 | 17 | 33 | 24 | 56 => 4
      case 20 | 28 => 6
      case 2 => 7
      case _ => 0)
    if needed == 0 then reset()

  private def reply(x: Int,y: Int = 0,z: Int = 0,w: Int = 0,count: Int = 1): Unit =
    out(0) = x; out(1) = y; out(2) = z; out(3) = w
    pos = 0; bytes = count*2

  private def signed(n: Int): Int = n.toShort.toInt
  private def mantissa(value: Int): (Int,Int) =
    val v = signed(value)
    val shift = leading(v)-17
    (v << shift,-shift)
  private def expand(value: Int,e: Int): Int =
    val normalizedExponent = e-(leading(value)-17)
    if value == 0 || normalizedExponent < -15 then 0
    else if normalizedExponent > 0 then value.sign*32767
    else if e < 0 then value >> -e else value << e

  // Target coordinates use 8.8 input. Raster coefficients instead carry an
  // extra bit of scale and use the horizon-corrected secant.
  private def scales(line: Int,power: Int,secant: (Int,Int)): (Int,Int) =
    val (k,e) = inverse(signed(offset+q(line,sinZ)),power)
    val scale = signed(q(k,plane._1))
    val exponent = e+plane._2
    (expand(scale,exponent),expand(signed(q(scale,secant._1)),exponent+secant._2))

  private def raster(): Unit =
    val (u,v) = scales(scan,7,rasterSecant)
    reply(q(u,cosA),q(v,-sinA),q(u,sinA),q(v,cosA),4)
    scan = signed(scan+1)

  private def target(x: Int,y: Int): Unit =
    val (u,v) = scales(y,8,targetSecant)
    val across = q(u,signed(x << 8))
    val along = q(v,signed(y << 8))
    reply(centerX+q(across,cosA)+q(along,-sinA),
      centerY-q(across,sinA)+q(along,cosA),count=2)

  private def attitude(): Unit =
    val m = matrices(command >> 4)
    val scale = in(0) >> 1
    val u = q(scale,cosine(in(1)))
    val v = q(scale,sine(in(1)))
    val sy = sine(in(2)); val cy = cosine(in(2))
    val sx = sine(in(3)); val cx = cosine(in(3))
    // Preserve the intermediate shifts in the scaled Z, X and Y products.
    m(0) = q(u,cy); m(1) = -q(v,cy); m(2) = q(scale,sy)
    val ux = q(u,sx); val vx = q(v,sx)
    val uc = q(u,cx); val vc = q(v,cx)
    m(3) = vc+q(ux,sy); m(4) = uc-q(vx,sy); m(5) = -q(q(scale,sx),cy)
    m(6) = vx-q(uc,sy); m(7) = ux+q(vc,sy); m(8) = q(q(scale,cx),cy)
    reset()

  // One sample per 128 normalized coefficients, rounded to nearest Q15.
  private val seeds = Array.tabulate(128) { i =>
    val denominator = i+128
    ((4194304+denominator/2)/denominator).min(32767)
  }
  private def inverse(value: Int,exponent: Int): (Int,Int) =
    if value == 0 then (32767,47)
    else
      val magnitude = math.abs(value).min(32767)
      val shift = Integer.numberOfLeadingZeros(magnitude)-17
      val normalized = magnitude << shift
      val power = 1+shift-exponent
      if normalized == 16384 then
        if value > 0 then (32767,power)
        else (-16384,power+1)
      else
        // Newton updates retain the sign of the truncation error.
        def refine(guess: Int): Int =
          val loss = q(-guess,q(normalized,guess))
          ((guess+loss)*2).toShort.toInt
        val estimate = refine(refine(seeds((normalized >> 7)-128)))
        (if value < 0 then -estimate else estimate,power)

  private val roots = Array.tabulate(49)(i => (32767*StrictMath.sqrt((16+i)/64.0)).toFloat.toInt)
  private def distance(squared: Int): Int =
    // The DSP normalizer sees a signed 16-bit high word and 15 low bits.
    val signed = (squared << 1) >> 1
    if signed == 0 then return 0
    val shift = Integer.numberOfLeadingZeros(if signed < 0 then ~signed else signed)-2
    val fraction = (signed << shift) >> (15+(shift & 1))
    val bin = fraction >> 9
    // Overflow can index the reciprocal samples preceding the root curve.
    def sample(index: Int): Int = if index < 16 then seeds(112+index) else roots(index-16)
    val base = sample(bin)
    val delta = sample(bin+1)-base
    // DSP-1 and DSP-1A displace odd interpolation intervals by one step.
    val correction = if legacyDistance && (bin & 1) != 0 then delta else 0
    (base + ((delta*(fraction & 511)) >> 9) - correction) >> (shift/2)

  private val origin = new Array[Int](3)
  private val normal = new Array[Int](3)
  private val horizontal = new Array[Int](3)
  private val vertical = new Array[Int](3)
  private var lens = 0
  private def camera(): Unit =
    val a = sine(in(5)); val b = cosine(in(5))
    val c = sine(in(6)); val d = cosine(in(6))
    normal(0) = q(-a,c); normal(1) = q(b,c); normal(2) = q(d,32767)
    horizontal(0) = q(b,32767); horizontal(1) = q(a,32767)
    vertical(0) = q(-a,d); vertical(1) = q(b,d); vertical(2) = q(-c,32767)
    lens = in(4)
    for i <- 0 to 2 do
      origin(i) = (in(i)+q(in(3),normal(i))-q(lens,normal(i))).toShort.toInt

    sinA = a
    cosA = b
    sinZ = c
    plane = mantissa(in(2)+q(in(3),normal(2)))
    val angle = in(6)
    val limit = limits(-plane._2)
    val tilt = angle.max(1-limit).min(limit)
    val slope = sine(tilt)
    val tiltCos = cosine(tilt)
    targetSecant = inverse(tiltCos,0)
    val radius = expand(signed(q(plane._1,targetSecant._1)),plane._2+targetSecant._2)
    val displacement = q(radius,slope)
    centerX = signed(in(0)+q(in(3),normal(0))+q(displacement,a))
    centerY = signed(in(1)+q(in(3),normal(1))-q(displacement,b))

    // Beyond the horizon limit, approximate the vertical offset and
    // curvature separately. The ground center above uses the original slope.
    var correction = 0
    var corrected = tiltCos
    if angle >= limit || angle <= -limit then
      val delta = if angle < 0 then angle.max(-32767)+limit else angle-limit-1
      val t = signed(~(delta << 2))
      val slopeTerm = 25736+q(q(t,5292),t)
      correction = -q(q(slopeTerm,t),lens)
      val square = signed(q(t,t))
      corrected = signed(tiltCos+q(q(square,10106+q(square,2598)),tiltCos))
    offset = signed(q(lens,corrected))
    rasterSecant = inverse(corrected,0)
    val (recip,power) = inverse(slope,0)
    val (verticalBase,shift) = mantissa(offset)
    val horizon = expand(-signed(q(verticalBase,recip)),shift+power)
    reply(correction,horizon,centerX,centerY,4)

  private def leading(n: Int) = Integer.numberOfLeadingZeros(if n < 0 then ~n else n)
  // Normalize a signed double word into a Q15 mantissa plus a shift count.
  private def normalize(n: Int): (Int,Int) =
    val product = (n << 1) >> 1
    val shift = leading(product)-2
    val mantissa = if shift == 4 then (product >> 15)*16 else (product << shift) >> 15
    (mantissa,shift)

  private def updateAngles(): Unit =
    val pitch = in(1)
    val sin = sine(in(2))
    val cos = cosine(in(2))
    val (secant,power) = inverse(cosine(pitch),0)
    val (tilt,shift) = mantissa(sine(pitch))
    // Z and Y use different signed combinations of the same two products.
    // Keep their full precision until each accumulator has been normalized.
    val u = in(3)*cos
    val f = in(4)*sin
    val (yaw,yawShift) = normalize(u-f)
    val (roll,rollShift) = normalize(u+f)
    val tangent = signed(q(secant,tilt))
    val dz = expand(signed(q(yaw,secant)),power-yawShift)
    val dx = q(in(3),sin)+q(in(4),cos)
    val dy = expand(signed(-q(roll,tangent)),power+shift-rollShift)
    reply(in(0)+dz,pitch+dx,in(2)+dy+in(5),count=3)

  private def project(): Unit =
    val offsets = Array.tabulate(3)(i => normalize(in(i)-origin(i)))
    val common = offsets.iterator.map(_._2).min
    val point = offsets.map { (mantissa,shift) =>
      // The DSP shift table starts at 0x7fff and has a discontinuity at 11.
      val weight = (shift-common) match
        case 0 => 32767
        case 11 => 1
        case n => 32768 >> n
      q(mantissa >> 1,weight)
    }
    def dot(axis: Array[Int]) =
      q(point(0),axis(0))+q(point(1),axis(1))+q(point(2),axis(2))
    val power = 17-common
    val depth = -dot(normal)
    val scaled = if power < 0 then depth >> -power else depth << power
    val (denominator,bits) = normalize((lens & 65535)+(if scaled == -1 then 0 else scaled >> 1))
    val (reciprocal,adjust) = inverse(denominator,0)
    val lensShift = leading(lens)-17
    val factor = q(reciprocal,lens << lensShift).toShort.toInt
    val exponent = bits-15-lensShift
    def coordinate(axis: Array[Int]) = expand(q(dot(axis),factor).toShort.toInt,exponent+power)
    reply(coordinate(horizontal),coordinate(vertical),expand(factor,exponent+adjust-7),count=3)

  // Data addresses are word offsets. Reuse the arithmetic tables, including
  // their different rounding rules. The shift table has a hole at $003c.
  private val parameters = Array(32767,256,128,541,200,206,72,2598,10106,
    206,25736,5292,1,249,252,255,252,249)
  private def dataWord(i: Int): Int = i match
    case 49 => 32767
    case 60 => 1
    case 98 => -32768
    case 99 => -27
    case 100 => 256
    case 534 => 25736
    case 535 | 539 => 128
    case 536 => 1023
    case 537 => 278
    case 538 => 2
    case _ if i < 34 => 0
    case _ if i <= 64 => 1 << (15-math.abs(49-i))
    case _ if i < 98 => 0
    case _ if i < 229 => seeds(i-101)
    case _ if i < 278 => roots(i-229)
    case _ if i < 406 => wave(i-278)
    case _ if i < 534 => wave(i-406+64)
    case _ if i < 797 => math.round(32768*StrictMath.acos((i-540)/256.0)/math.Pi).toInt
    case _ if i < 815 => parameters(i-797)
    case _ => -1

  private def execute(): Unit =
    val x = in(0); val y = in(1); val z = in(2)
    command match
      case 31 => bytes = 2048
      case 0 | 32 => reply(((x*y) >> 15) + (command >> 5))
      case 4 => reply(q(sine(x),y),q(cosine(x),y),count=2)
      case 8 | 24 | 40 | 56 =>
        val d = x.toLong*x+y.toLong*y+z.toLong*z
        if command == 8 then reply((2*d).toInt,(d >> 15).toInt,count=2)
        else if command == 40 then reply(distance(d.toInt))
        else reply(((d-in(3).toLong*in(3)) >> 15).toInt + (if command == 56 then 1 else 0))
      case 16 =>
        val (coefficient,power) = inverse(x,y)
        reply(coefficient,power,count=2)
      case 12 =>
        val c = cosine(x); val s = sine(x)
        reply(((y*c) >> 15)+((z*s) >> 15),((z*c) >> 15)-((y*s) >> 15),count=2)
      case 28 =>
        def turn(a: Int,b: Int,angle: Int): (Int,Int) =
          val s = sine(angle); val c = cosine(angle)
          ((q(a,c)+q(b,s)).toShort.toInt,(q(b,c)-q(a,s)).toShort.toInt)
        val (x1,y1) = turn(in(3),in(4),x)
        val (z2,x2) = turn(in(5),x1,y)
        val (y3,z3) = turn(y1,z2,z)
        reply(x2,y3,z3,count=3)
      case 20 => updateAngles()
      case 1 | 17 | 33 => attitude()
      case 3 | 19 | 35 | 11 | 27 | 43 | 13 | 29 | 45 =>
        val m = matrices(command >> 4)
        def dot(i: Int): Int =
          val column = (command & 15) == 3
          val base = if column then i else i*3
          val stride = if column then 3 else 1
          val a = x*m(base); val b = y*m(base+stride); val c = z*m(base+2*stride)
          if (command & 15) == 11 then (a+b+c) >> 15
          else (a >> 15)+(b >> 15)+(c >> 15)
        reply(dot(0),dot(1),dot(2),count=if (command & 15) == 11 then 1 else 3)
      case 2 =>
        camera()
      case 6 => project()
      case 10 => scan = x; raster()
      case 14 => target(x,y)
      case 15 => reply(0)
      case 47 => reply(0x0101)
