package scsnes

/** S-SMP ports, timers and SPC700 interpreter. The bootstrap is a separate
  * read overlay. All writes, including the ones under it, go to ARAM. */
final class Spc(private val bootstrap: Array[Int] = Spc.loader, private val flatBus: Bus = null):
  require(bootstrap.length == 64)
  val ram = new Array[Int](65536)
  val dsp = new Dsp(ram)
  val input, output = new Array[Int](4)
  // The host runs us to whole clocks. Preserve what was on the pins
  // at the midpoint even if it writes several times before clock end.
  private val midpointInput = new Array[Int](4)
  private var midpointMask = 0
  private[scsnes] def writeInput(port: Int,value: Int,afterMidpoint: Boolean): Unit =
    val bit = 1 << port
    if afterMidpoint && (midpointMask & bit) == 0 then
      midpointInput(port) = input(port)
      midpointMask |= bit
    input(port) = value

  private val timer, counter, divider, target = new Array[Int](3)
  // DSP echo may overwrite ARAM $00f0-$00ff. The S-SMP's I/O latches
  // remain independent of those bytes, including the two auxiliary ports.
  private var dspAddress, aux0, aux1 = 0
  private[scsnes] var a, x, y, p, s = 0
  private var extra = 0
  // Resume from saved registers. Completed bus accesses only replay
  // latched values, never a second read or write to the device.
  private object SliceEnd extends scala.util.control.ControlThrowable
  private val reads = new Array[Int](16)
  private var savedPc, savedA, savedX, savedY, savedP, savedS = 0
  private var completed, completedWaits, spent, position = 0
  private var budget = Int.MaxValue

  private def publish(address: Int,value: Int): Unit =
    if address == 0xf1 then
      if (value & 16) != 0 then
        input(0) = 0; input(1) = 0
      if (value & 32) != 0 then
        input(2) = 0; input(3) = 0
    else output(address-0xf4) = value

  // The IPL overlay is enabled at reset. Fetch its little-endian vector.
  var pc = bootstrap(62) | (bootstrap(63) << 8)
  private var control = 128
  private var hostIdle, halted = false
  private var haltIdle = false
  private var haltPhase = 0
  private def has(bit: Int) = (p & bit) != 0
  private def flag(bit: Int, state: Boolean): Unit = p = if state then p | bit else p & ~bit
  private def nz(v: Int, mask: Int = 255): Int =
    val r = v & mask
    flag(128,r > mask/2)
    flag(2,r == 0)
    r

  // The built-in SGB host can hand the SPC700 to a program supplied
  // over SOU_TRN, or leave it idle while servicing N-SPC commands.
  private[scsnes] def startSgbDriver(address: Int): Unit =
    spent = 0
    midpointMask = 0
    hostIdle = address < 0
    halted = false
    haltIdle = false
    haltPhase = 0
    if !hostIdle then
      control = 0
      pc = address & 65535
      s = 0xef
      p = 0
      test = 0x0a

  def run(clocks: Int): Unit =
    if clocks <= 0 then return
    if midpointMask != 0 then
      runSlice(1)
      midpointMask = 0
      if clocks > 1 then runSlice(clocks-1)
    else runSlice(clocks)

  private def runSlice(clocks: Int): Unit =
    var left = clocks
    try
      while left > 0 do
        if hostIdle then
          advance(left,left)
          return
        if halted && flatBus == null then
          advanceHalt(left)
          return
        if spent == 0 then
          savedPc = pc; savedA = a; savedX = x; savedY = y; savedP = p; savedS = s
          completed = 0
        budget = spent+left
        val total = execute(flatBus == null)
        left -= total-spent
        spent = 0
    catch
      case SliceEnd =>
        spent = budget
        pc = savedPc; a = savedA; x = savedX; y = savedY; p = savedP; s = savedS

  // The DSP shares ARAM with the CPU. Even a plain RAM store can
  // coincide with a sample fetch or echo write in the same instruction.
  private var elapsed, synced, waits = 0
  private var test = 0x0a
  private def timersEnabled = (test & 9) == 8
  private val ticks = Array(1,2,5,10)
  private def spend(count: Int,speed: Int): Unit =
    if flatBus != null then
      var i = 0
      while i < count do
        flatBus.idle()
        i += 1
      return
    val actual = count*ticks(speed)
    waits += actual-count
    val end = position+actual
    val from = spent.max(position)-position
    val until = budget.min(end)-position
    if until > from then
      advance(until-from,((until << speed)/ticks(speed))-((from << speed)/ticks(speed)))
    if end > budget then throw SliceEnd
    position = end
  private def speedAt(address: Int): Int =
    val io = (address & 0xfff0) == 0xf0 || (address >= 0xffc0 && (control & 128) != 0)
    if io then test >> 6 else (test >> 4)&3

  // A host slice can end inside either the repeated PC read or the
  // internal idle. Keep the timer clock ratio across partial waits.
  private def advanceHalt(clocks: Int): Unit =
    var left = clocks
    while left > 0 do
      val speed = if haltIdle then test >> 6 else speedAt(pc)
      val length = ticks(speed)
      val n = left.min(length-haltPhase)
      val end = haltPhase+n
      advance(n,((end << speed)/length)-((haltPhase << speed)/length))
      left -= n
      haltPhase = end
      if end == length then
        if !haltIdle then readData(pc)
        haltIdle = !haltIdle
        haltPhase = 0

  private def access(address: Int,reading: Boolean): Boolean =
    if elapsed < completed then
      elapsed += 1
      synced = elapsed
      if elapsed == completed then
        waits = completedWaits
        position = elapsed+waits
      return false
    val internal = test >> 6
    if elapsed > synced then spend(elapsed-synced,internal)
    elapsed += 1
    synced = elapsed
    if flatBus == null then
      val speed = speedAt(address)
      // Only odd-length waits sample between whole clock edges.
      if reading && (address & 0xfffc) == 0xf4 then
        val sample = position+(ticks(speed)+1)/2
        if spent < sample && sample <= budget then
          val port = address & 3
          val latched = (ticks(speed)&1) != 0 && (midpointMask & (1 << port)) != 0
          reads(elapsed) = if latched then midpointInput(port) else input(port)
      spend(1,speed)
    completed = elapsed
    completedWaits = waits
    true

  private def pulse(i: Int): Unit =
    if (control & (1 << i)) != 0 then
      timer(i) = (timer(i)+1) & 255
      if timer(i) == target(i) then
        timer(i) = 0
        counter(i) = (counter(i)+1) & 15

  private def writeTest(value: Int): Unit =
    if !has(32) then
      val was = timersEnabled
      test = value
      // The gated clock drives the timer on its falling edge. Disabling
      // a high clock line itself produces one last edge.
      if was && !timersEnabled then
        if divider(0) >= 64 then pulse(0)
        if divider(1) >= 64 then pulse(1)
        if divider(2) >= 8 then pulse(2)

  private def advance(count: Int,timerClocks: Int): Unit =
    dsp.advance(count)
    var i = 0
    while i < 3 do
      val period = if i == 2 then 16 else 128
      divider(i) += timerClocks
      while divider(i) >= period do
        divider(i) -= period
        if timersEnabled then pulse(i)
      i += 1

  private def read(addr: Int): Int =
    val t = addr & 65535
    if !access(t,true) then return reads(elapsed)
    if flatBus == null && (t & 0xfffc) == 0xf4 then return reads(elapsed)
    val data = if flatBus != null then flatBus.read(t) else readData(t)
    reads(elapsed) = data
    data

  private def readData(t: Int): Int =
    t match
      case 240 | 241 | 250 | 251 | 252 => 0
      case 242 => dspAddress
      case 243 => dsp.reg(dspAddress & 127)
      case 248 => aux0
      case 249 => aux1
      case 244 | 245 | 246 | 247 => input(t-244)
      case 253 | 254 | 255 =>
        val n = counter(t-253)
        counter(t-253) = 0
        n
      case n if n >= 0xffc0 && (control & 128) != 0 => bootstrap(n-0xffc0)
      case _ => if (test & 4) != 0 then 0x5a else ram(t)
  private def write(addr: Int,value: Int): Unit =
    val t = addr & 65535
    if !access(t,false) then return
    val v = value & 255
    if flatBus != null then return flatBus.write(t,v)
    if (test & 6) == 2 then ram(t) = v
    t match
      case 240 => writeTest(v)
      case 241 =>
        if (v & 48) != 0 then publish(t,v)
        var i = 0
        while i < 3 do
          if ((v & ~control) & (1 << i)) != 0 then
            counter(i) = 0; timer(i) = 0
          i += 1
        control = v
      case 242 => dspAddress = v
      case 243 => if dspAddress < 128 then dsp.write(dspAddress,v)
      case 248 => aux0 = v
      case 249 => aux1 = v
      case 250 | 251 | 252 => target(t-250) = v
      case 244 | 245 | 246 | 247 => publish(t,v)
      case _ => ()
  private def next(): Int =
    val v = read(pc)
    pc = (pc+1) & 65535
    v
  private def abs() = next() | (next() << 8)
  private def word(at: Int) = read(at) | (read(at+1) << 8)
  private def dp(addr: Int) = ((p & 32) << 3) | (addr & 255)
  private def pair(addr: Int) = read(dp(addr)) | (read(dp(addr+1)) << 8)
  private def push(v: Int): Unit =
    write(256+s,v)
    s = (s-1) & 255
  private def pop(): Int =
    s = (s+1) & 255
    read(256+s)
  private def pushPc(): Unit =
    push(pc >> 8)
    push(pc)
  private def call(dest: Int): Unit =
    elapsed += 1
    pushPc()
    pc = dest
  private def branch(take: Boolean): Unit =
    val rel = next().toByte
    if take then
      extra = 2
      pc = (pc+rel) & 65535
  private def afterIdle(value: Int): Int =
    elapsed += 1
    value
  private def addr(mode: Int,store: Boolean): Int = mode match
    case 4 => dp(next())
    case 5 => abs()
    case 6 => read(pc); dp(x)
    case 7 => pair(afterIdle(next())+x)
    case 20 => dp(afterIdle(next())+x)
    case 21 => afterIdle(abs())+x
    case 22 => afterIdle(abs())+y
    case 23 => if store then afterIdle(pair(next()))+y else pair(afterIdle(next()))+y
  private def alu(kind: Int,l: Int,r: Int): Int = kind match
    case 0 => nz(l | r)
    case 1 => nz(l & r)
    case 2 => nz(l ^ r)
    case 3 =>
      flag(1,l >= r)
      nz(l-r)
      l
    case 4 | 5 =>
      val rhs = if kind == 4 then r else r ^ 255
      val sum = l + rhs + (p & 1)
      flag(1,sum > 255)
      flag(8,((sum ^ l ^ rhs) & 16) != 0)
      flag(64,((sum ^ l) & (sum ^ rhs) & 128) != 0)
      nz(sum)
    case 7 => nz(r)
  private def shift(kind: Int,l: Int): Int =
    val carry = p & 1
    kind match
      case 0 | 1 => flag(1,l > 127); nz((l << 1) | (kind & carry))
      case 2 | 3 => flag(1,(l & 1) != 0); nz((l >> 1) | ((kind & carry) << 7))
      case 4 => nz(l-1)
      case 5 => nz(l+1)

  private val cycles = Array(
    2,8,4,5,3,4,3,6,2,6,5,4,5,4,6,8, 2,8,4,5,4,5,5,6,5,5,6,5,2,2,4,6,
    2,8,4,5,3,4,3,6,2,6,5,4,5,4,5,2, 2,8,4,5,4,5,5,6,5,5,6,5,2,2,3,8,
    2,8,4,5,3,4,3,6,2,6,4,4,5,4,6,6, 2,8,4,5,4,5,5,6,5,5,4,5,2,2,4,3,
    2,8,4,5,3,4,3,6,2,6,4,4,5,4,5,5, 2,8,4,5,4,5,5,6,5,5,5,5,2,2,3,6,
    2,8,4,5,3,4,3,6,2,6,5,4,5,2,4,5, 2,8,4,5,4,5,5,6,5,5,5,5,2,2,12,5,
    3,8,4,5,3,4,3,6,2,6,4,4,5,2,4,4, 2,8,4,5,4,5,5,6,5,5,5,5,2,2,3,4,
    3,8,4,5,4,5,4,7,2,5,6,4,5,2,4,9, 2,8,4,5,5,6,6,7,4,5,5,5,2,2,6,3,
    2,8,4,5,3,4,3,6,2,4,5,3,4,3,4,3, 2,8,4,5,4,5,5,6,3,4,5,4,2,2,4,3)

  private def move(at: Int,v: Int): Unit =
    read(at) // MOV stores first read the destination, including clear-on-read counters
    write(at,v)
  def step(): Int =
    if spent == 0 then completed = 0
    budget = Int.MaxValue
    val result = execute(false)-spent
    spent = 0
    result

  private def execute(scheduled: Boolean): Int =
    position = 0
    elapsed = 0
    synced = 0
    waits = 0
    if halted then
      // SLEEP and STOP keep repeating a program read and an internal
      // cycle. The host's idle SGB driver has no such bus activity.
      read(pc)
      spend(1,test >> 6)
      return 2+waits
    val op = next()
    if scheduled && (op == 0xef || op == 0xff) then
      halted = true
      return 1+waits
    val lo = op & 15
    val mode = op & 31
    val kind = op >> 5
    extra = 0
    // Implied operations read the next program byte without advancing PC.
    op match
      case 0x00 | 0x1c | 0x1d | 0x20 | 0x3c | 0x3d | 0x40 | 0x5c | 0x5d |
           0x60 | 0x7c | 0x7d | 0x80 | 0x9c | 0x9d | 0xbc | 0xbd | 0xdc |
           0xdd | 0xe0 | 0xfc | 0xfd | 0x0d | 0x2d | 0x4d | 0x6d | 0x0f |
           0x9e | 0x9f | 0xa0 | 0xbe | 0xc0 | 0xdf | 0xed | 0xcf | 0xef | 0xff => read(pc)
      case 0x6f | 0x7f | 0x8e | 0xae | 0xce | 0xee | 0xfe => read(pc); elapsed += 1
      case _ => ()
    if lo >= 4 && lo <= 7 then
      val at = addr(mode,kind == 6)
      if kind == 6 then move(at,a) else a = alu(kind,a,read(at))
    else if lo == 1 then
      read(pc)
      elapsed += 1
      pushPc()
      elapsed += 1
      pc = word(0xffde - (op >> 4)*2)
    else if lo == 2 || lo == 3 then
      val at = dp(next())
      val mask = 1 << kind
      val v = read(at)
      if lo == 3 then
        elapsed += 1
        branch(((v & mask) != 0) == (mode == 3))
      else write(at,if mode == 2 then v | mask else v & ~mask)
    else if mode == 16 then
      val bit = (op >> 6) match
        case 0 => 128
        case 1 => 64
        case 2 => 1
        case 3 => 2
      branch(has(bit) == ((op & 32) != 0))
    else if kind < 6 && (lo == 8 || lo == 9) then
      if mode == 8 then a = alu(kind,a,next())
      else
        if mode == 25 then read(pc)
        val rhs = if mode == 9 then read(dp(next())) else if mode == 24 then next() else read(dp(y))
        val at = dp(if mode == 25 then x else next())
        val v = alu(kind,read(at),rhs)
        if kind != 3 then write(at,v)
    else if kind < 6 && (lo == 11 || lo == 12) then
      if mode == 28 then a = shift(kind,a)
      else
        val at = if mode == 12 then abs() else if mode == 27 then dp(afterIdle(next())+x) else dp(next())
        write(at,shift(kind,read(at)))
    else if mode == 10 then
      val arg = abs()
      val at = arg & 8191
      val mask = 1 << (arg >> 13)
      val value = read(at)
      val b = (value & mask) != 0
      kind match
        case 0 => flag(1,has(1) || b)
        case 1 => flag(1,has(1) || !b)
        case 2 => flag(1,has(1) && b)
        case 3 => flag(1,has(1) && !b)
        case 4 => flag(1,has(1) != b)
        case 5 => flag(1,b)
        case 6 => elapsed += 1; write(at,if has(1) then value | mask else value & ~mask)
        case 7 => write(at,value ^ mask)
    else if mode == 26 && kind != 7 then
      val at = next()
      val ya = (y << 8) | a
      val low = read(dp(at))
      if kind == 0 || kind == 1 then write(dp(at),low+(if kind == 0 then -1 else 1))
      if kind >= 3 && kind <= 5 then elapsed += 1
      val rhs = if kind == 6 then 0 else low | (read(dp(at+1)) << 8)
      kind match
        case 0 | 1 =>
          val v = nz(rhs + (if kind == 0 then -1 else 1),65535)
          write(dp(at+1),v >> 8)
        case 6 =>
          write(dp(at),a)
          write(dp(at+1),y)
        case 2 => flag(1,ya >= rhs); nz(ya-rhs,65535)
        case 3 | 4 =>
          val operand = if kind == 3 then rhs else rhs ^ 65535
          val result = ya+operand+(if kind == 3 then 0 else 1)
          flag(1,result > 65535)
          flag(8,((ya ^ operand ^ result) & 4096) != 0)
          flag(64,((ya ^ result) & (operand ^ result) & 32768) != 0)
          a = result & 255; y = nz(result,65535) >> 8
        case 5 => a = rhs & 255; y = nz(rhs,65535) >> 8
    else op match
      case 0x00 => ()
      case 0x20 => p &= ~32
      case 0x40 => p |= 32
      case 0x60 => p &= ~1
      case 0x80 => p |= 1
      case 0xa0 => p |= 4
      case 0xc0 => p &= ~4
      case 0xe0 => p &= ~72
      case 0xed => p ^= 1
      case 0x0d => push(p)
      case 0x2d => push(a)
      case 0x4d => push(x)
      case 0x6d => push(y)
      case 0x8e => p = pop()
      case 0xae => a = pop()
      case 0xce => x = pop()
      case 0xee => y = pop()
      case 0x8d => y = nz(next())
      case 0xcd => x = nz(next())
      case 0xe8 => a = nz(next())
      case 0x1d => x = nz(x-1)
      case 0x3d => x = nz(x+1)
      case 0xdc => y = nz(y-1)
      case 0xfc => y = nz(y+1)
      case 0x5d => x = nz(a)
      case 0x7d => a = nz(x)
      case 0xdd => a = nz(y)
      case 0xfd => y = nz(a)
      case 0x9d => x = nz(s)
      case 0xbd => s = x
      case 0x0e | 0x4e =>
        val at = abs()
        val b = read(at)
        nz(a-b)
        read(at)
        write(at,if op == 14 then b | a else b & ~a)
      case 0x0f =>
        pushPc()
        push(p)
        elapsed += 1
        pc = word(0xffde)
        p = (p | 16) & ~4
      case 0x1e => alu(3,x,read(abs()))
      case 0x3e => alu(3,x,read(dp(next())))
      case 0x5e => alu(3,y,read(abs()))
      case 0x7e => alu(3,y,read(dp(next())))
      case 0xad => alu(3,y,next())
      case 0xc8 => alu(3,x,next())
      case 0x1f => pc = word(afterIdle(abs())+x)
      case 0x2f => branch(true)
      case 0x3f => call(abs())
      case 0x4f => call(0xff00 | next())
      case 0x5f => pc = abs()
      case 0x6f => pc = pop() | (pop() << 8)
      case 0x7f => p = pop(); pc = pop() | (pop() << 8)
      case 0x2e | 0xde =>
        val at = if op == 0xde then afterIdle(next())+x else next()
        branch(a != afterIdle(read(dp(at))))
      case 0x6e =>
        val t = dp(next())
        val v = (read(t)-1) & 255
        write(t,v)
        branch(v != 0)
      case 0xfe => y = (y-1) & 255; branch(y != 0)
      case 0x8f | 0xfa =>
        val v = if op == 0xfa then read(dp(next())) else next()
        val at = dp(next())
        if op == 0x8f then move(at,v) else write(at,v)
      case 0xaf => read(pc); elapsed += 1; write(dp(x),a); x = (x+1) & 255
      case 0xbf => read(pc); a = nz(read(dp(x))); x = (x+1) & 255
      case 0xc9 => move(abs(),x)
      case 0xcb => move(dp(next()),y)
      case 0xcc => move(abs(),y)
      case 0xd8 => move(dp(next()),x)
      case 0xd9 => move(dp(afterIdle(next())+y),x)
      case 0xdb => move(dp(afterIdle(next())+x),y)
      case 0xe9 => x = nz(read(abs()))
      case 0xeb => y = nz(read(dp(next())))
      case 0xec => y = nz(read(abs()))
      case 0xf8 => x = nz(read(dp(next())))
      case 0xf9 => x = nz(read(dp(afterIdle(next())+y)))
      case 0xfb => y = nz(read(dp(afterIdle(next())+x)))
      case 0x9f => a = nz((a >> 4) | (a << 4))
      case 0xcf =>
        val t = a*y
        a = t & 255; y = nz(t >> 8)
      case 0x9e =>
        val t = (y << 8) | a
        flag(8,(y & 15) >= (x & 15))
        flag(64,y >= x)
        if y < 2*x then
          a = nz(t/x); y = t%x
        else
          val d = t-(x << 9)
          a = nz(255-d/(256-x)); y = x+d%(256-x)
      case 0xdf =>
        if a > 153 || has(1) then
          a = (a+96) & 255
          p |= 1
        if (a & 15) > 9 || has(8) then a += 6
        a = nz(a)
      case 0xbe =>
        if a > 153 || !has(1) then
          a = (a-96) & 255
          p &= ~1
        if (a & 15) > 9 || !has(8) then a -= 6
        a = nz(a)
      case 0xef | 0xff => halted = true
    val total = cycles(op) + extra
    if total > synced then spend(total-synced,test >> 6)
    total+waits

object Spc:
  // Independently assembled SPC700 program implementing the port handshake.
  // Unlike the console IPL, the command dispatcher precedes the byte loop.
  // SPC700 code that reads the original firmware can use a supplied image.
  private val loader: Array[Int] =
    val code = new Array[Int](64)
    var pos = 0
    def emit(bytes: Int*): Unit =
      bytes.foreach { b =>
        code(pos) = b
        pos += 1
      }
    def branch(op: Int,target: Int): Unit = emit(op,(target-pos-2) & 255)
    emit(0xcd,239,0xbd,0xe8,0)         // stack, accumulator
    val clear = pos
    emit(0xc6,0x1d)
    branch(0xd0,clear)
    emit(0x8f,170,0xf4,0x8f,187,0xf5)
    val hello = pos
    emit(0x78,204,0xf4)
    branch(0xd0,hello)
    val command = pos
    emit(0xba,0xf6,0xda,0,0xba,0xf4) // destination address, command
    emit(0xc4,0xf4,0xdd,0x5d)        // ACK and test transfer mode
    emit(0xd0,3,0x1f,0,0)            // execute through the direct-page pointer
    val first = pos
    emit(0xeb,0xf4)
    branch(0xd0,first)
    val poll = pos
    emit(0x7e,0xf4,0xd0,11)          // only an exact counter match accepts data
    emit(0xe4,0xf5,0xcb,0xf4,0xd7,0,0xfc)
    branch(0xd0,poll)
    emit(0xab,1)
    // A page carry and a mismatched counter share the sign check.
    // Confirm a skipped count before dispatching another command.
    branch(0x10,poll)
    emit(0x7e,0xf4)
    branch(0x10,poll)
    branch(0x2f,command)
    require(pos == 62)
    emit(0xc0,0xff)
    code
