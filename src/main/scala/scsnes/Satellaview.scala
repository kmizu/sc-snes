package scsnes

/** BS-X memory controller. The lower and upper halves of the address
  * space have independent chip selects but share the two bank selectors.
  * CPU and DMA both pass through the same decoder. */
final class Satellaview(cart: Cartridge, media: BsMedia):
  private val psram = if media.mcc then new Array[Byte](0x80000) else Array.emptyByteArray
  private var active = media.direct match
    case None => 0x0bec
    case Some(m) => 0x68 | (if m == Mapping.HiROM then 4 else 0)
  private var next = active
  private var irqEnabled = 0
  media.pack.foreach(_.reset())

  private def bit(n: Int): Boolean = (active & (1 << n)) != 0
  private def port(n: Int,write: Int): Int =
    if write >= 0 then
      if n == 1 then irqEnabled = write & 128
      else if n >= 2 && n <= 13 then
        next = (next & ~(1 << n)) | ((write >> 7) << n)
      else if n == 14 && write >= 128 then active = next
    if n == 1 then irqEnabled else ((active >> n) & 1) << 7

  private def memory(bytes: Array[Byte],i: Int,write: Int): Int =
    if write >= 0 then bytes(i) = write.toByte
    bytes(i) & 255

  private def flash(offset: Int,open: Int,write: Int): Int =
    media.pack match
      case None => open
      case Some(pack) =>
        if write < 0 then pack.read(offset)
        else
          if !media.mcc || bit(12) then pack.write(offset,write,!media.mcc || bit(13))
          0

  // Negative return delegates to the standard SNES bus. A disconnected
  // cartridge window must instead drive no bits and preserve open bus.
  def access(addr: Int,open: Int,write: Int): Int =
    val bank = addr >>> 16
    val lo = addr & 65535
    if !media.mcc then
      // SA-1 selects a pack page after applying its own ROM bank registers.
      if cart.sa1 then return -1
      if cart.mapping == Mapping.LoROM then
        if bank >= 0xc0 && bank < 0xe0 then
          return flash(((bank & 31) << 15) | (lo & 32767),open,write)
        if cart.rom.length == 0x300000 && bank >= 0x80 && bank < 0xa0 && lo >= 32768 then
          return cart.linearRom(0x200000 | ((bank & 31) << 15) | (lo & 32767))
      else if bank >= 0xe0 then return flash(addr & 0x1fffff,open,write)
      return -1
    if lo >= 0x5000 && lo < 0x6000 && bank < 32 then
      if bank < 16 then return port(bank,write)
      return memory(cart.ram,((bank & 7) << 12) | (lo & 4095),write)

    val half = bank >>> 7
    val b = bank & 63
    val upper = (bank & 64) != 0
    val hi = bit(2)
    val ram = bit(3+half)
    if !upper && lo < 32768 then
      if lo < 0x6000 then return -1
      if hi && ram && b >= 32 then
        return memory(psram,(b << 13) | (lo & 8191),write)
      return open

    val linear = ((bank & 63) << 15) | (lo & 32767)
    if !upper && bit(7+half) && media.direct.isEmpty then
      return cart.linearRom(linear)
    val offset = if hi then addr & 0x3fffff else linear
    val page = (active >> 5) & 3
    if ram then
      val selected =
        if hi then (b >> 4) == page && (b & 8) == 0
        else ((bank & 127) >> 4) == page*2 || ((bank & 0x70) == 0x70 && lo < 32768)
      if selected then return memory(psram,offset & 0x7ffff,write)
    // The optional EX memory socket is unpopulated on the base board.
    if bit(9+half) then
      val ex = (active >> 11) & 1
      if (if hi then b >> 4 == ex*2 else ((bank & 127) >> 5) == ex*2) then return open
    flash(offset,open,write)
