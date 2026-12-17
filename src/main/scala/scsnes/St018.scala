package scsnes

import java.nio.file.{Files,Path}

/** SETA ST018. ARMv3 program and data ROM are user supplied. Host and
  * coprocessor communicate via two single-byte latches, not shared SRAM.
  */
private[scsnes] final class St018(cart: Cartridge,image: Array[Byte]) extends ArmV3 with Expansion:
  require(image.length == 0x28000)
  private val ram = new Array[Byte](16384)
  private var incoming,outgoing = -1
  private var held,signal = false
  private var delay = 65536
  private var timer,reload,remaining = 0
  private var pendingTimer = -1
  private[scsnes] def timerCount: Int = timer
  private var fraction = 0L
  private val rate = if cart.pal then 21281370 else 21477272
  private def status =
    (if delay == 0 then 128 else 0) | (if incoming >= 0 then 8 else 0) |
    (if signal then 4 else 0) | (if outgoing >= 0 then 1 else 0)
  def irq: Boolean = false
  private def port(addr: Int) = (addr & 0x40ff00) == 0x3800
  def readHost(addr: Int,dma: Boolean): Int =
    if !port(addr) then return -1
    (addr & 6) match
      case 0 =>
        val value = outgoing
        outgoing = -1
        value.max(0)
      case 2 => signal = false; 0
      case 4 => status
      case _ => 0
  def writeHost(addr: Int,value: Int): Unit =
    if port(addr) then
      (addr & 6) match
        case 2 => incoming = value & 255
        case 4 =>
          val reset = (value & 1) != 0
          if reset && !held then
            resetCore()
            incoming = -1
            outgoing = -1
            signal = false
            timer = 0
            reload = 0
            remaining = 0
            pendingTimer = -1
            delay = 65536
          held = reset
        case _ => ()
    else
      val i = cart.ramIndex(addr >>> 16,addr & 65535)
      if i >= 0 then cart.ram(i) = value.toByte

  private def memory(bytes: Array[Byte],i: Int,byte: Boolean): Int =
    if byte then bytes(i)&255
    else
      val j = i & ~3
      (bytes(j)&255) | ((bytes(j+1)&255)<<8) | ((bytes(j+2)&255)<<16) | (bytes(j+3)<<24)
  protected def load(address: Int,byte: Boolean): Int = (address >>> 29) match
    case 0 => memory(image,address & 0x1ffff,byte)
    case 5 => memory(image,0x20000+(address & 32767),byte)
    case 7 => memory(ram,address & 16383,byte)
    case 2 => (address & 63) match
      case 16 =>
        val value = incoming
        incoming = -1
        value.max(0)
      case 32 => status
      case _ => 0
    case 3 => 0x40404001
    case _ => fetchBus

  protected def store(address: Int,data: Int,byte: Boolean): Unit = (address >>> 29) match
    case 7 =>
      if byte then ram(address & 16383) = data.toByte
      else
        val i = address & 16380
        ram(i) = data.toByte
        ram(i+1) = (data >>> 8).toByte
        ram(i+2) = (data >>> 16).toByte
        ram(i+3) = (data >>> 24).toByte
    case 2 => (address & 63) match
      case 0 => outgoing = data & 255
      case 16 => signal = true
      case n @ (32 | 36 | 40) =>
        val shift = (n-32)*2
        reload = (reload & ~(255 << shift)) | ((data & 255) << shift)
      case 44 => pendingTimer = reload
      case _ => ()
    case _ => ()

  def run(clocks: Int): Unit =
    if held then return
    fraction += clocks.toLong * 21440000
    var budget = (fraction/rate).toInt
    fraction %= rate
    if delay > 0 then
      val elapsed = budget.min(delay)
      delay -= elapsed
      budget -= elapsed
    while budget > 0 do
      if remaining == 0 then remaining = stepArm()
      val elapsed = budget.min(remaining)
      remaining -= elapsed
      budget -= elapsed
      if timer > 0 then timer = (timer-elapsed).max(0)
      // Commit a timer write at the store boundary. No verified expiry
      // signal is known, so the counter saturates without asserting IRQ.
      if remaining == 0 && pendingTimer >= 0 then
        timer = pendingTimer
        pendingTimer = -1

private[scsnes] object St018:
  def firmware(dir: Path): Option[Array[Byte]] =
    val combined = dir.resolve("st018.rom")
    val code = dir.resolve("st018.program.rom")
    val data = dir.resolve("st018.data.rom")
    def read(path: Path,size: Int): Array[Byte] =
      require(Files.size(path) == size,s"ST018 firmware size: $path")
      Files.readAllBytes(path)
    if Files.isRegularFile(combined) then Some(read(combined,0x28000))
    else if Files.isRegularFile(code) && Files.isRegularFile(data) then Some(read(code,0x20000) ++ read(data,0x8000))
    else None
