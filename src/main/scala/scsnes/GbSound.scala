package scsnes

/** Four DMG channels clocked by the handheld divider. NR50 and NR51 feed
  * the analog cartridge inputs, sampled alongside the SNES DSP. */
private[scsnes] final class GbSound(booting: Boolean):
  private val reg = new Array[Int](48)
  private val masks = Array(0x80,0x3f,0,255,0xbf,255,0x3f,0,255,0xbf,
    0x7f,255,0x9f,255,0xbf,255,255,0,0,0xbf,0,0)
  private val duty = Array(1,129,135,126)
  private val length, phase, volume, timer, envelope = new Array[Int](4)
  private val enabled = new Array[Boolean](4)
  private var power = !booting
  private var step, shadow, sweepDelay, noise, waveByte = 0
  private var sweepOn, negate, waveAccess = false
  private val capacitor = new Array[Double](2)
  if power then
    reg(1) = 128
    reg(2) = 243
    reg(20) = 119
    reg(21) = 243

  private def frequency(ch: Int) = reg(ch*5+3) | (reg(ch*5+4) & 7) << 8
  private def dac(ch: Int) = if ch == 2 then reg(10) >= 128 else (reg(ch*5+2) & 248) != 0
  private def period(ch: Int): Int =
    if ch < 3 then (2048-frequency(ch)) << (if ch == 2 then 1 else 2)
    else ((reg(18) & 7)*16).max(8) << (reg(18) >> 4)
  private def pace(x: Int) = if (x & 7) == 0 then 8 else x & 7
  private def sweep(): Int =
    val delta = shadow >> (reg(0) & 7)
    val next = if (reg(0) & 8) == 0 then shadow+delta else
      negate = true
      shadow-delta
    if next > 2047 then enabled(0) = false
    next
  private def count(ch: Int): Unit =
    if length(ch) > 0 then
      length(ch) -= 1
      if length(ch) == 0 then enabled(ch) = false

  def sequence(): Unit =
    if !power then return
    if (step & 1) == 0 then
      var c = 0
      while c < 4 do
        if (reg(c*5+4) & 64) != 0 then count(c)
        c += 1
    if (step & 3) == 2 && sweepOn then
      sweepDelay -= 1
      if sweepDelay == 0 then
        sweepDelay = pace(reg(0) >> 4)
        if (reg(0) & 112) != 0 then
          val v = sweep()
          if v <= 2047 && (reg(0) & 7) != 0 then
            shadow = v
            reg(3) = v & 255
            reg(4) = (reg(4) & 248) | (v >> 8)
            sweep()
    if step == 7 then
      var c = 0
      while c < 4 do
        if c != 2 && enabled(c) then
          val e = reg(c*5+2)
          envelope(c) -= 1
          if envelope(c) == 0 then
            envelope(c) = pace(e)
            if (e & 7) != 0 then
              val v = volume(c)+(if (e & 8) != 0 then 1 else -1)
              volume(c) = v.max(0).min(15)
        c += 1
    step = (step+1) & 7

  private def trigger(ch: Int): Unit =
    if ch == 2 && enabled(2) && timer(2) == 2 then
      val index = ((phase(2)+1) & 31) >> 1
      if index < 4 then reg(32) = reg(32+index)
      else System.arraycopy(reg,32+(index & 12),reg,32,4)
    enabled(ch) = dac(ch)
    if length(ch) == 0 then
      length(ch) = if ch == 2 then 256 else 64
      if (step & 1) != 0 && (reg(ch*5+4) & 64) != 0 then count(ch)
    timer(ch) = period(ch)
    if ch == 2 then
      timer(2) += 6
      phase(2) = 0
      waveAccess = false
    else
      val e = reg(ch*5+2)
      volume(ch) = e >> 4
      envelope(ch) = pace(e)+(if step == 7 then 1 else 0)
    if ch == 3 then noise = 0x7fff
    if ch == 0 then
      shadow = frequency(0)
      sweepDelay = pace(reg(0) >> 4)
      negate = false
      sweepOn = (reg(0) & 0x77) != 0
      if (reg(0) & 7) != 0 then sweep()

  def cycle(): Unit =
    if !power then return
    waveAccess = false
    var c = 0
    while c < 4 do
      if enabled(c) then
        timer(c) -= 4
        while timer(c) <= 0 do
          if c < 2 then phase(c) = (phase(c)+1) & 7
          else if c == 2 then
            phase(2) = (phase(2)+1) & 31
            waveByte = reg(32+(phase(2) >> 1))
            waveAccess = timer(2) == 0
          else if reg(18) < 224 then
            val bit = (noise ^ (noise >> 1)) & 1
            noise = (noise >> 1) | bit << 14
            if (reg(18) & 8) != 0 then noise = (noise & ~64) | bit << 6
          timer(c) += period(c)
      c += 1
  def read(i: Int): Int =
    if i >= 32 then
      if !enabled(2) then reg(i)
      else if waveAccess then reg(32+(phase(2) >> 1)) else 255
    else if i == 22 then
      var v = if power then 240 else 112
      var c = 0
      while c < 4 do
        if enabled(c) then v |= 1 << c
        c += 1
      v
    else if i >= 22 then 255 else reg(i) | masks(i)

  def write(i: Int,v: Int): Unit =
    if i >= 32 then
      if !enabled(2) then reg(i) = v
      else if waveAccess then reg(32+(phase(2) >> 1)) = v
    else if i == 22 then
      power = v >= 128
      if !power then
        java.util.Arrays.fill(reg,0,22,0)
        java.util.Arrays.fill(enabled,false)
        java.util.Arrays.fill(phase,0)
        step = 0
        sweepOn = false
        waveByte = 0
    else if i < 22 then
      val ch = i/5
      if i == 1 || i == 6 || i == 11 || i == 16 then
        length(ch) = if ch == 2 then 256-v else 64-(v & 63)
      if !power then return
      val old = reg(i)
      reg(i) = v
      if i == 0 && negate && (v & 8) == 0 then enabled(0) = false
      if (i == 2 || i == 7 || i == 10 || i == 17) && !dac(ch) then enabled(ch) = false
      if (i % 5) == 4 then
        if (old & 64) == 0 && (v & 64) != 0 && (step & 1) != 0 then count(ch)
        if v >= 128 then trigger(ch)

  private def level(c: Int): Int =
    if !enabled(c) then 0
    else if c < 2 then ((duty(reg(c*5+1) >> 6) >> phase(c)) & 1)*volume(c)
    else if c == 3 then ((~noise) & 1)*volume(c)
    else
      val shift = (reg(12) >> 5) & 3
      val sample = if (phase(2) & 1) == 0 then waveByte >> 4 else waveByte & 15
      if shift == 0 then 0 else sample >> (shift-1)
  def mix(pcm: Array[Byte],offset: Int): Unit =
    var side = 0
    while side < 2 do
      val shift = if side == 0 then 4 else 0
      val mask = reg(21) >> shift
      var c,sum = 0
      while c < 4 do
        if (mask & (1 << c)) != 0 && dac(c) then sum += 15-2*level(c)
        c += 1
      val input = sum*(1+((reg(20) >> shift) & 7))*48
      val filtered = input-capacitor(side)
      capacitor(side) += filtered*0.0055
      val i = offset+side*2
      val sample = (pcm(i) & 255) | pcm(i+1) << 8
      val mixed = (sample+filtered.toInt).max(-32768).min(32767)
      pcm(i) = mixed.toByte
      pcm(i+1) = (mixed >> 8).toByte
      side += 1
