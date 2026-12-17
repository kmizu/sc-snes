package scsnes

/** Command-level DSP-1. Math is evaluated analytically, not via NEC firmware.
  * Words on the serial data port are little endian, angles wrap at 65536.
  * Projection and trig are approximations of the chip's fixed-point tables. */
final class Dsp1(cart: Cartridge) extends Expansion:
  private val in = new Array[Int](7)
  private val out = new Array[Int](4)
  private var command = -1
  private var received, needed, pos, bytes, scan = 0
  private val matrices = Array.ofDim[Double](3,9)
  private var eyeX, eyeY, eyeZ, centerX, centerY, focal, sinA, cosA, sinZ, cosZ = 0.0
  private val unit = math.Pi/32768.0
  private def radians(i: Int) = in(i)*unit
  private def round(d: Double) = math.round(d).toInt
  private def clamp(d: Double) = round(math.max(-32768.0,math.min(32767.0,d)))
  private def preciseSin(a: Double) = clamp(32768*math.sin(a))
  private def preciseCos(a: Double) = clamp(32768*math.cos(a))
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
        val result = (out(pos/2) >> (8*(pos & 1))) & 255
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
      case 0x07 => 15
      case 0x27 => 47
      case _ => op
    needed = 2*(command match
      case 10 | 15 | 47 => 1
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

  private def raster(): Unit =
    val scale = 256.0*eyeZ/(focal*cosZ + scan*sinZ)
    reply(clamp(scale*cosA),clamp(-scale*sinA/cosZ),clamp(scale*sinA),clamp(scale*cosA/cosZ),4)
    scan += 1

  private def attitude(): Unit =
    val m = matrices(command >> 4)
    val scale = in(0)/65536.0
    val a = radians(1); val b = radians(2); val c = radians(3)
    val sa = math.sin(a); val ca = math.cos(a)
    val sb = math.sin(b); val cb = math.cos(b)
    val sc = math.sin(c); val cc = math.cos(c)
    m(0) = scale*ca*cb; m(1) = -scale*sa*cb; m(2) = scale*sb
    m(3) = scale*(sa*cc + ca*sc*sb); m(4) = scale*(ca*cc - sa*sc*sb); m(5) = -scale*sc*cb
    m(6) = scale*(sa*sc - ca*cc*sb); m(7) = scale*(ca*sc + sa*cc*sb); m(8) = scale*cc*cb
    reset()

  private def execute(): Unit =
    val x = in(0); val y = in(1); val z = in(2)
    command match
      case 0 | 32 => reply(((x*y) >> 15) + (command >> 5))
      case 4 => reply((preciseSin(radians(0))*y) >> 15,(preciseCos(radians(0))*y) >> 15,count=2)
      case 8 | 24 | 40 | 56 =>
        val d = x.toLong*x+y.toLong*y+z.toLong*z
        if command == 8 then reply((2*d).toInt,(d >> 15).toInt,count=2)
        else if command == 40 then reply(math.sqrt(d.toDouble).toInt)
        else reply(((d-in(3).toLong*in(3)) >> 15).toInt + (if command == 56 then 1 else 0))
      case 16 =>
        if x == 0 then reply(32767,47,count=2)
        else
          var v = 32768.0/x
          var exp = -y
          while math.abs(v) >= 1 do
            v /= 2
            exp += 1
          if v == 0.5 then reply(32767,exp-1,count=2) else reply(clamp(v*32768),exp,count=2)
      case 12 =>
        val c = preciseCos(radians(0)); val s = preciseSin(radians(0))
        reply(((y*c) >> 15)+((z*s) >> 15),((z*c) >> 15)-((y*s) >> 15),count=2)
      case 28 =>
        val a = radians(0); val b = radians(1); val c = radians(2)
        val xx = in(3)*math.cos(a)+in(4)*math.sin(a)
        val yy = in(4)*math.cos(a)-in(3)*math.sin(a)
        val zz = in(5)*math.cos(b)+xx*math.sin(b)
        reply(round(xx*math.cos(b)-in(5)*math.sin(b)),round(yy*math.cos(c)+zz*math.sin(c)),round(zz*math.cos(c)-yy*math.sin(c)),count=3)
      case 20 =>
        val u = in(3)*math.cos(radians(2))-in(4)*math.sin(radians(2))
        reply(x+round(u/math.cos(radians(1))),y+round(in(3)*math.sin(radians(2))+in(4)*math.cos(radians(2))),z+in(5)-round(u*math.tan(radians(1))),count=3)
      case 1 | 17 | 33 => attitude()
      case 3 | 19 | 35 | 11 | 27 | 43 | 13 | 29 | 45 =>
        val m = matrices(command >> 4)
        def dot(i: Int): Int =
          if (command & 15) == 3 then round(x*m(i)+y*m(i+3)+z*m(i+6))
          else round(x*m(i*3)+y*m(i*3+1)+z*m(i*3+2))
        reply(dot(0),dot(1),dot(2),count=if (command & 15) == 11 then 1 else 3)
      case 2 =>
        sinA = math.sin(radians(5)); cosA = math.cos(radians(5))
        sinZ = math.sin(radians(6)); cosZ = math.max(0.001,math.cos(radians(6)))
        focal = in(4)
        eyeX = x-in(3)*sinA*sinZ; eyeY = y+in(3)*cosA*sinZ; eyeZ = z+in(3)*cosZ
        centerX = eyeX+eyeZ*sinA*sinZ/cosZ
        centerY = eyeY-eyeZ*cosA*sinZ/cosZ
        reply(0,clamp(-focal*cosZ/sinZ),round(centerX),round(centerY),4)
      case 6 =>
        val u = (x-eyeX)*cosA+(y-eyeY)*sinA
        val v = (y-eyeY)*cosA-(x-eyeX)*sinA
        val scale = focal/math.max(1.0,-v*sinZ-(z-eyeZ)*cosZ)
        reply(clamp(u*scale),clamp((v*cosZ-(z-eyeZ)*sinZ)*scale),clamp(256*scale),count=3)
      case 10 => scan = x; raster()
      case 14 =>
        val d = eyeZ/(focal*cosZ+y*sinZ)
        reply(round(centerX+d*(x*cosA-y*sinA/cosZ)),round(centerY+d*(x*sinA+y*cosA/cosZ)),count=2)
      case 15 => reply(0)
      case 47 => reply(0x0101)
