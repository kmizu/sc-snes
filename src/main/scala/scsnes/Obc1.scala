package scsnes

/** Two 544-byte sprite tables in the cartridge's battery-backed 8 KiB RAM. */
final class Obc1(cart: Cartridge) extends Expansion:
  def irq = false
  def run(clocks: Int): Unit = ()
  private val ram = cart.ram
  private def index = ram(0x1ff6) & 127
  private def base = if (ram(0x1ff5) & 1) == 0 then 0x1c00 else 0x1800
  private def select(addr: Int): Int =
    if (addr & 0x40e000) != 0x6000 then -1
    else (addr & 8191) match
      case a if a >= 0x1ff0 && a <= 0x1ff3 => base + index*4 + (a & 3)
      case 0x1ff4 => base + 512 + index/4
      case a => a

  def readHost(addr: Int,dma: Boolean): Int =
    val i = select(addr)
    if i < 0 then -1 else ram(i) & 255

  def writeHost(addr: Int,v: Int): Unit =
    val i = select(addr)
    if i >= 0 then
      if (addr & 65535) == 0x7ff4 then
        val shift = 2*(index & 3)
        ram(i) = ((ram(i) & ~(3 << shift)) | ((v & 3) << shift)).toByte
      else ram(i) = v.toByte
