package scsnes

/** Bridge between the SGB CPU's LCD and JOYP pins and the SNES cartridge bus. */
private[scsnes] final class Icd2:
  var host: SgbHost = null
  private val rows = Array.ofDim[Int](4,320)
  private val pads = Array.fill(4)(255)
  private val packet, incoming = new Array[Int](16)
  private var ready = false
  private var bits = -1
  private var active, row, selected, offset, player, players = 0
  private var select = 0x30

  def blank(): Unit =
    if host != null then host.disabled()
    rows.foreach(java.util.Arrays.fill(_,0))
    active = 0
    row = 0
  def scanline(y: Int,pixels: Array[Int]): Unit =
    val buf = rows(active)
    var x = 0
    while x < 160 do
      var l,h = 0
      var i = 0
      while i < 8 do
        val v = pixels(x+i)
        l = (l << 1) | (v & 1)
        h = (h << 1) | (v >> 1)
        i += 1
      val p = x*2 + (y & 7)*2
      buf(p) = l
      buf(p+1) = h
      x += 8
    if host != null then host.scanline(y,buf)
    if (y & 7) == 7 then
      active = (active+1) & 3
      row = if y == 143 then 136 else y+1
    else row = y & 0xf8

  def buttons: Int =
    val pad = pads(player)
    var value = 15
    if select == 48 then value -= player
    if (select & 16) == 0 then value &= pad
    if (select & 32) == 0 then value &= pad >> 4
    192 | select | value
  def multiplayer(mode: Int): Unit =
    players = if mode == 2 then 0 else mode
    player &= players
  def joy(v: Int): Unit =
    val next = v & 48
    // A rising P15 advances the pad ID, even without a direction read.
    if (select & 32) == 0 && (next & 32) != 0 then player = (player+1) & players
    if next == 0 then
      bits = 0
      java.util.Arrays.fill(incoming,0)
    else if select == 48 && next != 48 then
      if bits == 128 then
        if next == 32 then
          incoming.copyToArray(packet)
          ready = true
          if host != null then host.packet(packet,this)
        bits = -1
      else if bits >= 0 then
        if next == 16 then incoming(bits >> 3) |= 1 << (bits & 7)
        bits += 1
    select = next
  // The optional 256-byte boot ROM performs this exchange itself. When it is
  // absent, present one checksummed block every four LCD frames before $0100.
  def header(bytes: Array[Byte],block: Int): Int =
    packet(0) = 0xf1+block*2
    var sum = 0
    var i = 0
    while i < 14 do
      val addr = 0x104+block*14+i
      val value = if addr <= 0x14f then bytes(addr) & 255 else 0
      packet(i+2) = value
      sum += value
      i += 1
    packet(1) = sum & 255
    ready = true
    packet.iterator.map(Integer.bitCount).sum

  def read(addr: Int): Int = (addr & 0x780f) match
    case 0x6000 => row | active
    case 0x6002 => if ready then 1 else 0
    case 0x600f => 0x61
    case a if a >= 0x7800 =>
      val b = if offset < 320 then rows(selected)(offset) else 255
      offset = (offset+1) & 511
      b
    case a if a >= 0x7000 =>
      if a == 0x7000 then ready = false
      packet(a & 15)
    case _ => -1
  def write(addr: Int,v: Int): Unit = (addr & 0x780f) match
    case 0x6001 =>
      selected = v & 3
      offset = 0
    case 0x6003 =>
      multiplayer((v >> 4) & 3)
    case a if a >= 0x6004 && a <= 0x6007 => pads(a & 3) = v
    case _ => ()
