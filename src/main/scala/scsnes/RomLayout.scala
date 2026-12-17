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

  // For a 24 Mbit image the final MiB occurs twice on a 32 Mbit bus.
  // The unweighted sum alone is invariant under all page permutations.
  private[scsnes] def checksum24(data: Array[Byte],total: Int): Int =
    var sum = total
    for page <- 0x200000 until 0x300000 by 32768 do
      val start = source(page,data.length)
      var i = start
      while i < start+32768 do
        sum += data(i) & 255
        i += 1
    sum & 65535

object RomLayout:
  final class InvalidSize(val layout: RomLayout) extends IllegalArgumentException(layout.toString)
  def named(value: String): Option[RomLayout] = values.find(_.toString.equalsIgnoreCase(value))
