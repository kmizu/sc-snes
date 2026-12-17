package scsnes

/** Small original LoROM host for users without a dumped SNES-side SGB BIOS.
  * Streams the LCD through ICD2 and SNES DMA. SGB-aware games use BG3
  * under a BG1 border and read up to four pads via the second-port tap. */
private[scsnes] object SgbBios:
  def image(enhanced: Boolean = false): Array[Byte] =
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
    set(0x2105,if enhanced then 1 else 0)
    set(if enhanced then 0x2109 else 0x2107,0x20)
    set(0x210b,if enhanced then 3 else 0)
    val scroll = if enhanced then 0x2112 else 0x210e
    set(scroll,255)
    set(scroll,3)
    set(0x2121,0)
    for color <- SgbHost.defaultColors do
      set(0x2122,color)
      set(0x2122,color >> 8)
    set(0x2115,128)
    word(0x2116,0x2000)
    transfer(0,1,0x18,0x9000,2048)
    word(0x2116,0)
    transfer(0,9,0x18,0x9cff,16)
    set(0x212c,if enhanced then 4 else 1)
    if enhanced then set(0x4201,255)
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
    if enhanced then
      emit(0x20,0,0x82) // JSR $8200
      emit(0x20,0,0x83) // JSR $8300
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
    if enhanced then
      require(pc <= 0x200)
      pc = 0x200
      // P2 is JOY2. An adapter on port 2 also supplies P3 on JOY4.
      for (source,dest) <- Seq(0x1a -> 5,0x1e -> 6) do
        emit(0xae,source+1,0x42,0xbd,0,0x9b,0x85,2,0xad,source,0x42)
        emit(0x4a,0x4a,0x4a,0x29,16,0x05,2,0x49,255,0x8d,dest,0x60)
      // Probe D1 while strobing. Without a tap, report P4 released.
      set(0x4016,1)
      emit(0xad,0x17,0x40,0x9c,0x16,0x40,0x29,2)
      branch(0xd0,"tap")
      set(0x6007,255)
      emit(0x60)
      mark("tap")
      set(0x4201,127)
      emit(0xa2,8)
      mark("serial")
      emit(0xad,0x17,0x40,0x4a,0x26,3,0xca)
      branch(0xd0,"serial")
      emit(0xa6,3,0xbd,0,0x9b,0x85,2,0xad,0x17,0x40)
      emit(0x29,1,0x0a,0x0a,0x0a,0x0a,0x05,2,0x49,255,0x8d,7,0x60)
      set(0x4201,255)
      emit(0x60)
      // JUMP transfers control to guest 65C816 code. Use real long
      // indirect jumps so the guest may replace the NMI address in WRAM.
      pc = 0x300
      emit(0xa5,0xb7)
      branch(0xf0,"return")
      emit(0x18,0xfb,0x20,0x10,0x83) // CLC / XCE / JSR $8310
      emit(0x38,0xfb,0x64,0xb7) // return via a bank-zero RTS
      mark("return")
      emit(0x60)
      pc = 0x310
      emit(0xdc,0xb8,0,0xdc,0xbb,0)
      for vector <- Seq(0x7fea,0x7ffa) do
        rom(vector) = 0x13
        rom(vector+1) = 0x83.toByte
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
