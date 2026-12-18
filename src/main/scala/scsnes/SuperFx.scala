package scsnes

// S-CPU address decoding only. The GSU has its own internal memory map.
private[scsnes] enum GsuBoard:
  case C0N, CA, CB

  def ramOffset(addr: Int): Int =
    val bank = addr >>> 16
    val b = bank & 127
    if bank == 126 || bank == 127 then -1
    else if this == C0N then
      if b >= 96 then addr else -1
    else if (addr & 0x40e000) == 0x6000 then addr & 8191
    else if (b & 126) == 112 && (bank < 128 || this == CA) then addr
    else -1

  def romSelected(addr: Int): Boolean =
    val b = (addr >>> 16) & 127
    if this == C0N then b < 32 && (addr & 32768) != 0
    else (this == CA || addr < 0x800000) && b < 96 && (addr & 0x408000) != 0

private[scsnes] object GsuBoard:
  // Normalized image SHA-256 and board IDs from ares mia/Database/Super Famicom.bml.
  // Modified and unidentified images retain the common mirrored CA layout.
  private val known = Map(
    "bc819454a2082f93b03ad3dc11795eb8cd4ccec72a41560462a91b6f0edd432f" -> C0N,
    "e4df822294a12919b35cd73a1ca24105418ca2c2bc5e08f887fe1d10b3e4f200" -> C0N,
    "2a25bf4c1a4fc64f9312ddf039f5b3e8949054cbaeb4f86d1ccd9ea2bb779643" -> C0N,
    "3857b5294ea8f7468849437bb2d8271564e8a0ff30774622e9c872bcbd53a84d" -> C0N,
    "82e39dfbb3e4fe5c28044e80878392070c618b298dd5a267e5ea53c8f72cc548" -> C0N,
    "2c0bac12a7866fad1cb306da768a201c12f2520332df1ef51cba1576db21ff06" -> C0N,
    "bd763c1a56365c244be92e6cffefd318780a2a19eda7d5baf1c6d5bd6c1b3e06" -> CB,
    "aceb9ac7cfd68e6740de47ad1a19be70d4efe3974caa4aa8ec50b0a0a6672e47" -> CB,
    "824f07e93c9ad38fe408af561e8979e3c0211f0c6c98aeb6e6bc85cd6f9edc91" -> CB,
    "1c12660c99571692d2fba4ba871a1086b115486697e789f85fb939c55eeec7c7" -> CB,
    "d45e26eb10c323ecd480e5f2326b223e29264c3adde67f48f0d2791128e519e8" -> CB,
    "9b4957466798bbdb5b43a450bbb60b2591ae81d95b891430f62d53ca62e8bc7b" -> CB)
  def identify(id: String): GsuBoard = known.getOrElse(id,CA)

/** Super FX (GSU) cartridge. R15 addresses the byte being prefetched, so
  * a taken jump still executes the instruction in the one-byte pipeline.
  * Cache and memory costs approximate the two GSU clock settings. */
final class SuperFx private[scsnes](cart: Cartridge,board: GsuBoard) extends Expansion:
  def this(cart: Cartridge) = this(cart,GsuBoard.identify(cart.id))
  private val r = new Array[Int](16)
  private var hostLow = 0
  private[scsnes] def register(n: Int): Int = r(n)
  private val cache = new Array[Int](512)
  private val valid = new Array[Boolean](32)
  private val ram = cart.ram
  private val mask = ram.length-1
  private val vectors = Array(0,1,0,1,4,1,0,1,0,1,8,1,0,1,12,1)
  private var sfr, pbr, rombr, rambr, cfgr, screen, mode, speed, cbr = 0
  private var src, dst, color, options, last, budget = 0
  private var pipe = 1
  private var romData, romTicks = 0
  private def requestRom(): Unit =
    romTicks = 6-speed
    sfr |= 64
  private var ramTicks, ramAddress, ramData = 0
  private var highPending = false
  private def advancePorts(ticks: Int): Unit =
    if ramTicks > 0 && (mode & 8) != 0 then
      ramTicks -= ticks
      if ramTicks <= 0 then
        ramWrite(ramAddress,ramData)
        if highPending then
          highPending = false
          ramAddress ^= 1
          ramData >>= 8
          ramTicks += 6-speed
          if ramTicks <= 0 then ramWrite(ramAddress,ramData)
        ramTicks = math.max(0,ramTicks)
    if romTicks > 0 && (mode & 16) != 0 then
      romTicks = math.max(0,romTicks-ticks)
      if romTicks == 0 then
        romData = memory(rombr,r(14))
        sfr &= ~64
  private var jumped = false
  private def flag(f: Int,b: Boolean): Unit = sfr = if b then sfr | f else sfr & ~f
  private def has(f: Int) = (sfr & f) != 0
  def irq: Boolean = has(32768)
  private def invalidate(): Unit = java.util.Arrays.fill(valid,false)
  private def stop(): Unit =
    head = 0; tail = 0
    budget = 0
    sfr &= ~32
    pipe = 1
    src = 0; dst = 0
  private def ramRead(offset: Int) = ram(offset & mask) & 255
  private def ramWrite(offset: Int,v: Int): Unit = ram(offset & mask) = v.toByte
  private def memory(bank: Int,a: Int): Int =
    if bank < 64 then cart.linearRom((bank << 15) | (a & 32767))
    else if bank < 96 then cart.linearRom(((bank & 31) << 16) | a)
    else ramRead((bank << 16) | a)

  // RAN selects the GSU only while GO is set. Its internal RAM port and
  // delayed stores remain independent of CPU and DMA bus visibility.
  private def ownsRam = has(32) && (mode & 8) != 0
  def readHost(addr: Int,dma: Boolean): Int =
    val b = (addr >> 16) & 127
    val a = addr & 65535
    if b < 64 && a >= 0x3000 && a < 0x3500 then
      // A10 is not decoded. The holes between the GPRs, control
      // registers and cache must never trigger a register side effect.
      val port = a & 0x3ff
      if has(32) && port != 0x30 && port != 0x31 && port != 0x3b then 0
      else if port >= 0x100 && port < 0x300 then cache((port-0x100+cbr) & 511)
      else if port < 32 then (r(port/2) >> (8*(port & 1))) & 255
      else (port-0x30) match
        case 0 => sfr & 255
        case 1 =>
          val hi = sfr >> 8
          sfr &= 32767
          hi
        case 4 => pbr
        case 6 => rombr
        case 11 => 4
        case 12 => rambr
        case 14 => cbr & 255
        case 15 => cbr >> 8
        case _ => 0
    else if board.romSelected(addr) then
      if has(32) && (mode & 16) != 0 then vectors(a & 15) else memory(b,a)
    else
      val offset = board.ramOffset(addr)
      if offset < 0 || ownsRam then -1 else ramRead(offset)

  def writeHost(addr: Int,v: Int): Unit =
    val bank = (addr >> 16) & 127
    val a = addr & 65535
    val offset = board.ramOffset(addr)
    if offset >= 0 then
      if !ownsRam then ramWrite(offset,v)
    else if bank < 64 && a >= 0x3000 && a < 0x3500 then
      val port = a & 0x3ff
      if has(32) && port != 0x30 && port != 0x3a then return
      if port >= 0x100 && port < 0x300 then
        val i = (port-0x100+cbr) & 511
        cache(i) = v
        if (i & 15) == 15 then valid(i >> 4) = true
      else if port < 32 then
        // The S-CPU stages one byte shared by all 16 registers.
        // Only the committing write can initiate a ROM read or set GO.
        if (port & 1) == 0 then hostLow = v
        else
          val n = port >> 1
          r(n) = (v << 8) | hostLow
          if n == 14 then requestRom()
          if n == 15 then sfr |= 32
      else (port-0x30) match
        case 0 =>
          if has(32) && (v & 32) == 0 then
            stop()
            cbr = 0
            invalidate()
          sfr = (sfr & 0xff40) | (v & 62)
        case 1 => sfr = (sfr & 255) | ((v & 0x93) << 8)
        case 4 => pbr = v & 127; invalidate()
        case 7 => cfgr = v
        case 8 => screen = v << 10
        case 9 => speed = v & 1
        case 10 => mode = v
        case _ => ()

  private def accessesRam(op: Int): Boolean =
    (op >= 0x30 && op <= 0x3b) || (op >= 0x40 && op <= 0x4b) ||
      op == 0x90 || (((op >= 0xa0 && op <= 0xaf) || op >= 0xf0) && has(0x300))
  // Account for operands and the next pipeline byte before advancing R15.
  // A line filled by one byte is a hit for subsequent bytes of this instruction.
  private def fetchCost(op: Int): Int =
    val short = op >= 0xa0 && op <= 0xaf
    if accessesRam(op) && (mode & 8) == 0 then return -1
    val count = if op >= 0xf0 then 3 else if short || (op >= 5 && op < 16) then 2 else 1
    val granted = (mode & (if pbr < 96 then 16 else 8)) != 0
    var filled = -1
    var cost = 0
    var i = 0
    while i < count do
      val line = ((r(15)+i-cbr) & 65535) >> 4
      if line < 32 && (valid(line) || line == filled) then cost += 2-speed
      else if !granted then return -1
      else if line >= 32 then cost += 6-speed
      else
        cost += 16*(6-speed)
        filled = line
      i += 1
    cost

  private def fetch(): Int =
    val pc = r(15)
    val offset = (pc-cbr) & 65535
    if offset >= 512 then
      memory(pbr,pc)
    else
      val line = offset >> 4
      if !valid(line) then
        var i = 0
        while i < 16 do
          cache(line*16+i) = memory(pbr,(pc & 0xfff0)+i)
          i += 1
        valid(line) = true
      cache(offset)
  private def immediate(): Int =
    val b = pipe
    r(15) = (r(15)+1) & 65535
    pipe = fetch()
    b
  private def put(n: Int,v: Int): Unit =
    r(n) = v & 65535
    if n == 14 then requestRom()
    if n == 15 then jumped = true
  private def nz(v: Int,sign: Int = 32768): Int =
    flag(2,(v & 65535) == 0)
    flag(8,(v & sign) != 0)
    v & 65535
  private def load(a: Int,single: Boolean): Int =
    last = a
    val address = (rambr << 16) | a
    budget -= (if single then 5 else 6)
    ramRead(address) | (if single then 0 else ramRead(address ^ 1) << 8)
  private def store(a: Int,v: Int,single: Boolean): Unit =
    last = a
    val address = (rambr << 16) | a
    ramAddress = address
    ramData = v
    highPending = !single
    ramTicks = 6-speed
  private def setColor(v: Int): Unit =
    val high = if (options & 12) != 0 then color & 240 else v & 240
    color = high | ((if (options & 4) != 0 then v >> 4 else v) & 15)

  private final class PixelRow:
    var key = -1
    var dirty = 0
    val planes = new Array[Int](8)
  private var active = new PixelRow
  private var previous = new PixelRow

  // RPIX may write back two rows and then read eight planes. Each entry
  // represents one plane, with a separate read phase for masked writes.
  private val addresses = new Array[Int](24)
  private val masks = new Array[Int](24)
  private val values = new Array[Int](24)
  private var head, tail, pixelTicks, readBit, readDst, result = 0

  private def rowBase(key: Int,bpp: Int): Int =
    val y = key >> 5
    val x = (key & 31)*8
    val height = if (options & 16) != 0 then 3 else ((mode >> 2) & 1) | ((mode >> 4) & 2)
    val tile = if height == 3 then
      ((y & 128) << 2) | ((x & 128) << 1) | ((y & 120) << 1) | ((x >> 3) & 15)
    else (x >> 3)*(16+height*4) + (y >> 3)
    screen + tile*bpp*8 + (y & 7)*2

  private def enqueue(key: Int,bpp: Int,row: PixelRow,read: Boolean): Unit =
    val base = rowBase(key,bpp)
    var plane = 0
    while plane < bpp do
      addresses(tail) = base + (plane >> 1)*16 + (plane & 1)
      masks(tail) = if read then 0 else row.dirty
      values(tail) = if read then 1 << plane else row.planes(plane) & row.dirty
      tail += 1
      plane += 1
    if !read then row.dirty = 0

  private def rotate(key: Int,bpp: Int): Unit =
    if previous.dirty != 0 then enqueue(previous.key,bpp,previous,false)
    val spare = previous
    previous = active
    active = spare
    active.key = key

  private def finishPixelPhase(): Unit =
    val addr = addresses(head)
    val bits = masks(head)
    if bits != 0 && bits != 255 then
      values(head) |= ramRead(addr) & ~bits
      masks(head) = 255
    else
      if bits == 0 then
        if (ramRead(addr) & readBit) != 0 then result |= values(head)
        if head+1 == tail then put(readDst,nz(result))
      else ramWrite(addr,values(head))
      head += 1
    pixelTicks = 6-speed

  private def plot(read: Boolean): Unit =
    val x = r(1) & 255
    val y = r(2) & 255
    val key = y*32 + (x >> 3)
    val bit = 128 >> (x & 7)
    val bpp = (mode & 3) match
      case 0 => 2
      case 1 | 2 => 4
      case 3 => 8
    head = 0; tail = 0
    pixelTicks = 6-speed
    if read then
      if previous.dirty != 0 then enqueue(previous.key,bpp,previous,false)
      if active.dirty != 0 then enqueue(active.key,bpp,active,false)
      result = 0; readBit = bit; readDst = dst
      enqueue(key,bpp,active,true)
    else
      r(1) = (r(1)+1) & 65535
      val opaque = (options & 1) != 0 || (color & (if bpp < 8 || (options & 8) != 0 then 15 else 255)) != 0
      if !opaque then return
      if active.key != key then rotate(key,bpp)
      val c = if bpp < 8 && (options & 2) != 0 && ((x ^ y) & 1) != 0 then color >> 4 else color
      var plane = 0
      while plane < 8 do
        active.planes(plane) = (active.planes(plane) & ~bit) | (if (c & (1 << plane)) != 0 then bit else 0)
        plane += 1
      active.dirty |= bit
      if active.dirty == 255 then rotate(key,bpp)

  def run(clocks: Int): Unit =
    if !has(32) then
      advancePorts(clocks)
      return
    var remaining = clocks
    budget += clocks
    while budget > 0 && has(32) do
      while head < tail do
        val granted = (mode & 8) != 0
        val elapsed = if granted then math.min(pixelTicks,remaining) else remaining
        advancePorts(elapsed)
        budget -= elapsed
        remaining -= elapsed
        if granted then
          pixelTicks -= elapsed
          if pixelTicks == 0 then finishPixelPhase()
        if remaining == 0 then return
      // A word store cannot issue its second byte until the first leaves the port.
      if highPending then
        val stall = if (mode & 8) == 0 then remaining else math.min(remaining,ramTicks)
        advancePorts(stall)
        remaining -= stall
        budget -= stall
        if remaining == 0 then return
      val op = pipe
      val cost = fetchCost(op)
      if cost < 0 then
        advancePorts(remaining)
        budget = 0
        return
      // Credit from prior slices has already advanced the independent ROM port.
      if budget < cost then
        advancePorts(remaining)
        return
      val unused = math.min(remaining,budget-cost)
      advancePorts(remaining-unused)
      remaining = unused
      val sync = op == 0xef || (op == 0xdf && (sfr & 0x300) != 0x200)
      val syncRam = accessesRam(op) || (op == 0xdf && (sfr & 0x300) == 0x200)
      val pending = if sync then romTicks else if syncRam then ramTicks else 0
      if pending > 0 then
        val wait = math.min(pending,remaining)
        advancePorts(wait)
        remaining -= wait
        budget -= wait
        if (sync && romTicks > 0) || (syncRam && ramTicks > 0) then
          advancePorts(remaining)
          budget = cost
          return
      budget -= cost
      pipe = fetch()
      jumped = false
      execute(op)
      if !jumped then r(15) = (r(15)+1) & 65535
    advancePorts(remaining)
    if !has(32) then budget = 0

  private def execute(op: Int): Unit =
    val n = op & 15
    val alt = (sfr >> 8) & 3
    val one = (alt & 1) != 0
    val two = (alt & 2) != 0
    val l = r(src)
    val rhs = if two then n else r(n)
    val carry = (sfr >> 2) & 1
    op match
      case 0 =>
        stop()
        if (cfgr & 128) == 0 then sfr |= 32768
      case 1 => ()
      case 2 =>
        val base = r(15) & 0xfff0
        if base != cbr then
          cbr = base
          invalidate()
      case 3 =>
        flag(4,(l & 1) != 0)
        put(dst,nz(l >> 1))
      case 4 =>
        flag(4,(l & 32768) != 0)
        put(dst,nz((l << 1) | carry))
      case b if b < 16 =>
        val displacement = immediate().toByte.toInt
        val take = b match
          case 5 => true
          case 6 | 7 => (has(8) == has(16)) == (b == 6)
          case 8 | 9 => has(2) == (b == 9)
          case 10 | 11 => has(8) == (b == 11)
          case 12 | 13 => has(4) == (b == 13)
          case _ => has(16) == (b == 15)
        if take then put(15,r(15)+displacement)
        return
      case b if b < 32 =>
        if !has(4096) then
          dst = n
          return
        put(n,l)
      case b if b < 48 =>
        src = n; dst = n; sfr |= 4096
        return
      case b if b < 60 => store(r(n),l,one)
      case 60 =>
        r(12) = nz(r(12)-1)
        if r(12) != 0 then put(15,r(13))
      case b if b < 64 =>
        sfr = (sfr & ~4096) | ((b & 3) << 8)
        return
      case b if b < 76 => put(dst,load(r(n),one))
      case 76 => plot(one)
      case 77 => put(dst,nz((l << 8) | (l >> 8)))
      case 78 => if one then options = l & 31 else setColor(l)
      case 79 => put(dst,nz(~l))
      case b if b < 96 =>
        val value = l+rhs+(if one then carry else 0)
        flag(4,value > 65535)
        flag(16,((value ^ l) & (value ^ rhs) & 32768) != 0)
        put(dst,nz(value))
      case b if b < 112 =>
        val v = if alt == 3 then r(n) else rhs
        val value = l-v-(if alt == 1 then 1-carry else 0)
        flag(4,value >= 0)
        flag(16,((l ^ value) & (l ^ v) & 32768) != 0)
        val result = nz(value)
        if alt != 3 then put(dst,result)
      case 112 =>
        val merged = (r(7) & 0xff00) | (r(8) >> 8)
        put(dst,merged)
        flag(8,(merged & 0x8080) != 0)
        flag(16,(merged & 0xc0c0) != 0)
        flag(4,(merged & 0xe0e0) != 0)
        flag(2,(merged & 0xf0f0) != 0)
      case b if b < 128 => put(dst,nz(l & (if one then ~rhs else rhs)))
      case b if b < 144 =>
        put(dst,nz(if one then (l & 255)*(rhs & 255) else l.toByte*rhs.toByte))
        if (cfgr & 32) == 0 then budget -= 2
      case 144 => store(last,l,false)
      case b if b < 149 => r(11) = (r(15)+n) & 65535
      case 149 => put(dst,nz(l.toByte.toInt))
      case 150 =>
        flag(4,(l & 1) != 0)
        put(dst,nz(if one && l == 65535 then 0 else l.toShort >> 1))
      case 151 =>
        flag(4,(l & 1) != 0)
        put(dst,nz((l >> 1) | (carry << 15)))
      case b if b < 158 =>
        if one then
          pbr = r(n) & 127
          put(15,l)
          cbr = l & 0xfff0
          invalidate()
        else put(15,r(n))
      case 158 => put(dst,nz(l & 255,128))
      case 159 =>
        val product = l.toShort*r(6).toShort
        if one then r(4) = product & 65535
        flag(4,(product & 32768) != 0)
        put(dst,nz(product >> 16))
        budget -= (if (cfgr & 32) != 0 then 6 else 14)
      case b if b < 176 || b >= 240 =>
        val short = b < 176
        val data = if short then immediate() else immediate() | (immediate() << 8)
        val addr = if short then data*2 else data
        if one then put(n,load(addr,false))
        else if two then store(addr,r(n),false)
        else put(n,if short then data.toByte.toInt else data)
      case b if b < 192 =>
        if !has(4096) then
          src = n
          return
        flag(16,(r(n) & 128) != 0)
        put(dst,nz(r(n)))
      case 192 => put(dst,nz(l >> 8,128))
      case b if b < 208 => put(dst,nz(if one then l ^ rhs else l | rhs))
      case b if b < 223 => put(n,nz(r(n)+1))
      case 223 =>
        if alt == 3 then rombr = l & 127
        else if two then rambr = l & 1
        else setColor(romData)
      case b if b < 239 => put(n,nz(r(n)-1))
      case 239 =>
        val data = romData
        val result = alt match
          case 0 => data
          case 1 => (data << 8) | (l & 255)
          case 2 => (l & 0xff00) | data
          case _ => data.toByte.toInt
        put(dst,result)
    src = 0; dst = 0
    sfr &= ~0x1300
