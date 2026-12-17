package scsnes

import java.nio.file.Path
import java.nio.ByteBuffer
import java.nio.charset.StandardCharsets

/** Exercise both CPUs through the real cartridge bus. Screen hashes include
  * the diagnostic's own PASS/FAIL text, as well as the position of every tile. */
object SgbChecks:
  private def screen(p: Ppu): String =
    require(p.width == 256 && p.rows == 224)
    val image = ByteBuffer.allocate(256*224*4)
    for y <- 0 until 224; x <- 0 until 256 do image.putInt(p.pixels(y*512+x))
    Cartridge.digest(image.array())

  private def play(file: Path): Unit =
    val m = new Machine(Cartridge.load(file))
    val checkpoints = Map(
      1200 -> "665e046057cbb8033fafbbf84c1f4023fa70452ec6333b75d1a0414bfb86eaf9", // title
      1400 -> "311f97de4b91e105c5449656ca710445331bce6c236a0aa0446625cc662e06fb", // Plains
      1620 -> "d3513ae727616d73aabe072a0a7c929bc5f8f98ccf500f00f913c836194ef037", // center
      1645 -> "f2d33a00e65a997004fff8cc31f58809b080b5c51b6916ca205bb309603eeccf", // right
      1680 -> "7d7ec8aeac4054d36440d128342810b2562775d6653d504a0c50fe86b4b97cb2") // scroll
    val dsp = m.apu.dsp
    var audible = 0
    for frame <- 1 to 1680 do
      m.pads(0) =
        if (frame > 1000 && frame <= 1010) || (frame > 1200 && frame <= 1210) then Buttons.mask(3)
        else if (frame > 1400 && frame <= 1410) || (frame > 1600 && frame <= 1610) then Buttons.mask(8)
        else if frame > 1620 && frame <= 1635 then Buttons.mask(7) | Buttons.mask(8)
        else if frame > 1635 && frame <= 1645 then Buttons.mask(7)
        else if frame > 1645 && frame <= 1660 then Buttons.mask(6)
        else 0
      m.frame()
      if frame >= 1500 then
        var i = 1
        while i < dsp.samples*4 do
          if dsp.pcm(i).toInt.abs > 3 then audible += 1
          i += 2
      checkpoints.get(frame).foreach { expected =>
        val actual = screen(m.ppu)
        require(actual == expected,s"Tobu Tobu Girl frame $frame output $actual")
      }
    require(audible > 10000,s"Tobu Tobu Girl audio $audible")
    println("SGB Tobu Tobu Girl title, Plains, movement, scrolling and PCM verified")

  private def enhancements(root: Path): Unit =
    // Keep the tests independent of a user's external BIOS and SGB boot ROM.
    def game(name: String) =
      val cart = Cartridge.load(root.resolve(name+".gb"),root)
      require(cart.gb.exists(g => g.enhanced && g.builtinHost))
      new Machine(cart)
    val sketch = game("magic")
    val check = Map(
      120 -> "14954820a0159fecb6ad1eee7f2e7e75089f05ae2ff23c2358e3f44fd762becc",
      300 -> "2cf5ff10a4deecc113eab7c06f027144b5f55725f125f316ffcc505fe90c26a4",
      360 -> "0e4ddbc09d87d0df525b52410786a9c3c557633cc5dd16d8c6b50c64c8996bda")
    for f <- 1 to 360 do
      sketch.pads(0) = if f >= 240 && f < 249 then Buttons.mask(3)
        else if f >= 300 && f < 320 then Buttons.mask(7) else 0
      sketch.frame(check.contains(f))
      check.get(f).foreach { expected =>
        val p = sketch.ppu
        val actual = screen(p)
        require(p.r(44) == 5 && (p.pixels(90*512+23) & 0xffffff) == 0xff0000,"Magic Screen border")
        require(actual == expected,s"Magic Screen frame $f: $actual")
      }
    println("SGB Magic Screen border, title, drawing area and line verified")
    val versus = game("dmg-vs-sgb")
    var effect = false
    for f <- 1 to 240 do
      versus.pads(0) = if f >= 180 && f < 190 then Buttons.mask(8) else 0
      versus.frame(f == 120 || f == 240)
      if f == 120 then
        require(screen(versus.ppu) == "65b6e14403a0f6df757bc740e137526ca6388b72186f091c412db577efafae04")
      if f > 180 && (versus.apu.dsp.reg(0x4c) & 128) != 0 && peak(versus) > 256 then effect = true
    require(screen(versus.ppu) == "9ab542f4279730eeb11525fce396951fcab3f22897c9d075c8a818cfc61c5607" && effect)
    println("SGB DMG vs Super Game Boy palette and SOUND effect verified")

    val music = game("sgb-music")
    val first, second = scala.collection.mutable.Set.empty[Int]
    var frames, quiet, longest = 0
    for f <- 1 to 2860 do
      music.pads(0) =
        if (f >= 120 && f < 130) || (f >= 460 && f < 470) then Buttons.mask(8)
        else if f >= 360 && f < 370 then Buttons.mask(0)
        else if f >= 410 && f < 420 then Buttons.mask(7)
        else 0
      music.frame(false)
      val level = peak(music)
      val regs = music.apu.dsp.reg
      val pitch = regs(2) | (regs(3) << 8)
      if f == 100 then
        require(music.apu.ram(0x2b00) == 0x1e && music.apu.ram(0x2b01) == 0x2b && level == 0)
      if f > 380 && f < 450 then require(level == 0,s"music pause: $level")
      if level > 512 && f > 120 && f < 360 then
        frames += 1
        first += pitch
      if level > 512 && f > 460 && f <= 620 then second += pitch
      // Track two alternates rests with held notes in repeated patterns.
      // Releasing at a call or return used to silence almost 500 frames.
      if f > 460 then
        quiet = if level <= 256 then quiet+1 else 0
        longest = math.max(longest,quiet)
        require(level < 32767,s"track two clipped at frame $f")
    require(frames > 100 && first.size >= 3 && second.size >= 2 && first.intersect(second).isEmpty,
      s"music: first=$first second=$second frames=$frames")
    require(longest <= 60,s"track two quiet for $longest frames")
    println(s"SGB SOU_TRN score, pitch, pause and 2400 frames of track two verified (longest quiet interval $longest)")

  private def peak(m: Machine): Int =
    val d = m.apu.dsp
    var i, max = 0
    while i < d.samples*4 do
      max = math.max(max,math.abs((d.pcm(i) & 255) | (d.pcm(i+1) << 8)))
      i += 2
    max

  def main(args: Array[String]): Unit =
    val root = Path.of("target/rom-tests/sgb")
    enhancements(root)
    val tests = Seq(
      ("cpu_instrs-cpu_instrs",3300,"fa90dc359b282101182052852edb80f029d18da3975e736b92dbde5942b865b6"),
      ("instr_timing-instr_timing",300,"72e4155dd8cf196930b1c3f1034d6c7dcd4046cb9a7d9794b87974bab2515b0b"),
      ("mem_timing-mem_timing",300,"4b81499f4de0412425ffc1e21c3acd90753f306c6a40079b131f7710cd3c31f6"),
      ("mem_timing-2-mem_timing",300,"346afab745a6120cb05aa0e0f7b8c1da983c4d9c71885ba6c147e54253027533"),
      ("halt_bug",300,"6480ab2f6998bce7e4dc4f83c1a47f178aec0afbd193243440330d94c726e9fb"),
      ("dmg_sound-dmg_sound",2300,"25cfff74e11434e90273752a90ebac016f55e7a00b96be15c6dad3987950b3bb"))
    for (name,end,expected) <- tests do
      val game = Cartridge.load(root.resolve(name+".gb"))
      val m = new Machine(game)
      val adapter = m.expansion.asInstanceOf[SuperGameBoy]
      var frame = 0
      while frame < end do
        m.frame(frame >= end-2)
        frame += 1
      require(!adapter.gb.cpu.locked && adapter.gb.clocks >= 70000L*end,name)
      val actual = screen(m.ppu)
      require(actual == expected,s"$name SNES output $actual")
      if game.ram.nonEmpty then
        val s = game.ram
        require(s.take(4).sameElements(Array[Byte](0,-34,-80,97)),name)
        val text = new String(s,4,500,StandardCharsets.US_ASCII).takeWhile(_ != 0)
        val count = if name.startsWith("dmg_sound") then 12 else 3
        require(text.contains("Passed") && (1 to count).forall(i => text.contains(f"$i%02d:ok")),text)
      println(s"SGB $name PASS screen verified after $end SNES frames")
    play(root.resolve("tobu.gb"))
