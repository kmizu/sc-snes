package scsnes

import java.nio.file.{Files,Path,StandardOpenOption}

/** Explicit, offline migration of the incompatible Harid name in the
  * FantasyAnime save set. No automatic renaming in the emulator. */
object RestoreHarid:
  private val stride = 2730
  private val imported = java.util.HexFormat.of.parseHex("58df21b350505050")

  // Slot data starts after a two-byte file prefix and a two-byte sum.
  // The 65816 loop carries within each group of four ADC instructions.
  private def checksum(data: Array[Byte], slot: Int): Int =
    val base = slot*stride
    var result = slot+1
    for offset <- 4 to stride by 2 do
      val carry = if offset%8 == 4 then 0 else result >>> 16
      val word = (data(base+offset) & 255) | ((data(base+offset+1) & 255) << 8)
      result = (result & 65535) + word + carry
    result & 65535

  def main(args: Array[String]): Unit =
    require(args.length == 3,"Japanese ROM, original SRAM, new SRAM")
    val cart = Cartridge.load(Path.of(args(0)))
    require(cart.id == "3efa91f18cc6cd012bc213ff421813c113df51e62f68180cc54c782f21616897","Unrecognized ROM revision")
    val source = Path.of(args(1))
    require(Files.size(source) == 8192)
    val data = Files.readAllBytes(source)
    var fixed = 0
    for slot <- 0 to 2 do
      val base = slot*stride
      val name = base+250
      if data(base+4) == 4 && data.slice(name,name+8).sameElements(imported) then
        val sum = checksum(data,slot)
        require(data(base+2) == sum.toByte && data(base+3) == (sum >> 8).toByte,s"Invalid slot ${slot+1}")
        Array.copy(cart.rom,0x3d14a0,data,name,8)
        val updated = checksum(data,slot)
        data(base+2) = updated.toByte
        data(base+3) = (updated >> 8).toByte
        fixed += 1
    require(fixed > 0,"No matching name")
    Files.write(Path.of(args(2)),data,StandardOpenOption.CREATE_NEW)
    println(s"Restored ハリード in $fixed slots")
