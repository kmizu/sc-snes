package scsnes

/** Physical order of copier pages, independent of the SNES bus mapping.
  * Offsets point from the console's image into the input file. */
enum RomLayout:
  case Auto, Plain, Type1, Type2, GD24

  def accepts(length: Int): Boolean = this match
    case Type1 => length % 0x10000 == 0
    case Type2 => length % 0x100000 == 0
    case GD24 => length == 0x300000
    case _ => true

  private[scsnes] def source(address: Int,length: Int): Int = this match
    case Plain => address
    case Type1 | GD24 =>
      // The first half holds odd pages. GD24 rotates the three
      // 512 KiB chunks containing the even pages by one position.
      val within = (address >> 16)*0x8000 + (address & 0x7fff)
      if (address & 0x8000) != 0 then within
      else if this == Type1 then length/2 + within
      else 0x180000 + (within+0x80000)%0x180000
    case Type2 =>
      // Transpose a 4 x 4 grid of 64 KiB banks within each MiB.
      val bank = (address >> 16) & 15
      (address & ~0xf0000) | ((bank%4*4 + bank/4) << 16)
    case Auto => throw new IllegalStateException("Unresolved copier layout")

  private[scsnes] def decode(data: Array[Byte]): Array[Byte] =
    if this == Plain then return data
    val ordered = new Array[Byte](data.length)
    for page <- data.indices by 32768 do
      System.arraycopy(data,source(page,data.length),ordered,page,32768)
    ordered

object RomLayout:
  // Copier layouts permute complete 32 KiB pages. Sum the physical pages
  // once, then walk each candidate's mirrored bus without decoding copies.
  private[scsnes] def checksums(data: Array[Byte]): RomLayout => Int =
    val pages = data.length / 32768
    val sums = Array.tabulate(pages) { page =>
      var sum = 0
      var i = page*32768
      val end = i+32768
      while i < end do
        sum += data(i) & 255
        i += 1
      sum
    }
    val total = sums.sum
    val capacity = Integer.highestOneBit(pages-1)*2
    order =>
      var sum = total
      for page <- pages until capacity do
        val logical = Cartridge.mirror(page,pages)
        sum += sums(order.source(logical*32768,data.length)/32768)
      sum & 65535

  final class InvalidSize(val layout: RomLayout) extends IllegalArgumentException(layout.toString)
  def named(value: String): Option[RomLayout] = values.find(_.toString.equalsIgnoreCase(value))
