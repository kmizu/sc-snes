package scsnes

/** Small original LoROM host for users without a dumped SNES-side SGB BIOS.
  * All transfers are ordinary 65C816 instructions, ICD2 reads and SNES DMA.
  * It displays the four LCD shades and forwards controller 1. */
private[scsnes] object SgbBios:
  def image(): Array[Byte] =
    val rom = new Array[Byte](32768)
    val labels = scala.collection.mutable.Map.empty[String,Int]
    val fixups = scala.collection.mutable.ArrayBuffer.empty[(Int,String)]
    var pc = 0
    def emit(bytes: Int*): Unit =
      bytes.foreach { n => rom(pc) = n.toByte; pc += 1 }
    def mark(s: String): Unit = labels(s) = pc
    def branch(op: Int,label: String): Unit =
      fixups += ((pc+1,label))
      emit(op,0)
    def set(port: Int,data: Int): Unit = emit(0xa9,data,0x8d,port,port >> 8)
    def word(port: Int,data: Int): Unit =
      set(port,data)
      set(port+1,data >> 8)
    def transfer(channel: Int,control: Int,target: Int,source: Int,size: Int): Unit =
      val base = 0x4300+channel*16
      word(base,control | target << 8)
      word(base+2,source)
      set(base+4,source >> 16)
      word(base+5,size)
      set(0x420b,1 << channel)

    emit(0x78,0xd8) // SEI, CLD
    set(0x2100,128)
    set(0x2105,0)
    set(0x2107,0x20)
    set(0x210b,0)
    set(0x210e,255)
    set(0x210e,3)
    set(0x2121,0)
    for color <- Seq(0x739b,0x4a90,0x2d88,0x10a3) do
      set(0x2122,color)
      set(0x2122,color >> 8)
    set(0x2115,128)
    word(0x2116,0x2000)
    transfer(0,1,0x18,0x9000,2048)
    word(0x2116,0)
    transfer(0,9,0x18,0x9cff,16)
    set(0x212c,1)
    set(0x4200,1)
    word(0x4300,0x8008) // fixed $00:7800 to WMDATA
    word(0x4302,0x7800)
    set(0x4304,0)
    set(0x2183,0)
    word(0x4310,0x1801)
    set(0x4314,0x7e)
    emit(0x64,0) // next character row to copy
    set(0x6003,0x81)
    mark("poll")
    emit(0xad,0x10,0x42)
    branch(0x10,"check")
    // During VBlank, upload the complete 20 x 18 tile set from WRAM.
    word(0x2116,8)
    word(0x4312,0x2000)
    word(0x4315,5760)
    set(0x420b,2)
    set(0x2100,15)
    emit(0xae,0x19,0x42,0xbd,0,0x9b,0x85,2,0xad,0x18,0x42)
    emit(0x4a,0x4a,0x4a,0x29,16,0x05,2,0x49,255,0x8d,4,0x60)
    mark("check")
    emit(0xae,0,0x60,0xbd,0,0x98,0xc5,0)
    branch(0xf0,"poll")
    branch(0xb0,"copy")
    emit(0x64,0)
    branch(0x80,"poll")
    mark("copy")
    // X holds the sampled row/buffer pair. Read the oldest pending buffer.
    emit(0x85,1,0x38,0xe5,0,0xc9,4)
    branch(0x90,"slot")
    emit(0xe6,0)
    branch(0x80,"poll")
    mark("slot")
    emit(0x8a,0x38,0xe5,1,0x18,0x65,0,0x29,3,0x8d,1,0x60)
    emit(0xa6,0,0xbd,0,0x99,0x8d,0x81,0x21,0xbd,0,0x9a,0x8d,0x82,0x21)
    word(0x4305,320)
    set(0x420b,1)
    emit(0xe6,0,0x4c,labels("poll"),0x80 | (labels("poll") >> 8))
    for (i,label) <- fixups do
      val d = labels(label)-i-1
      require(d == d.toByte)
      rom(i) = d.toByte
    for y <- 0 until 18 do
      val dest = 0x2000+y*320
      rom(0x1900+y) = dest.toByte
      rom(0x1a00+y) = (dest >> 8).toByte
      for x <- 0 until 20 do
        val offset = 0x1000+((y+5)*32+x+6)*2
        val tile = 1+y*20+x
        rom(offset) = tile.toByte
        rom(offset+1) = (tile >> 8).toByte
    for b <- 0 until 256 do
      val y = b >> 3
      rom(0x1800+b) = (if y == 17 && (b & 1) == 0 then 18 else y).toByte
      rom(0x1b00+b) = ((b & 3) | ((b & 4) << 1) | ((b & 8) >> 1) |
        ((b & 16) << 3) | ((b & 32) << 1) | ((b & 128) >> 2)).toByte
    "SC-SNES GB HOST".getBytes(java.nio.charset.StandardCharsets.US_ASCII).copyToArray(rom,0x7fc0)
    rom(0x7fd5) = 0x20
    rom(0x7fd7) = 5
    rom(0x7ffd) = 0x80.toByte
    rom
