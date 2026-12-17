package scsnes

/** Adaptive binary range decoder. A row is a byte in mode 0 and eight
  * palette indices in modes 1 and 2. Each stream owns its own predictors. */
private[scsnes] final class Spc7110Decoder(mode: Int,start: Int,read: Int => Int):
  import Spc7110Decoder.*
  require(mode >= 0 && mode <= 2)
  val depth = 1 << mode
  private val states, invert = new Array[Int](32)
  private var source = start+1
  private var range = 256
  private var code = read(start)
  private var remaining, reservoir = 0
  private var history = 0L
  private val recent = Array.tabulate(16)(identity)
  private val candidates = new Array[Int](16)

  private def symbol(ctx: Int): Int =
    val state = states(ctx)
    val split = range-prob(state)
    var value = invert(ctx)
    if code < split then
      range = split
      if range < 128 then states(ctx) = usual(state)
    else
      code -= split
      range = prob(state)
      value ^= 1
      if range > 80 then invert(ctx) = value
      states(ctx) = rare(state)
    while range < 128 do
      if remaining == 0 then
        reservoir = read(source)
        source += 1
        remaining = 8
      remaining -= 1
      range *= 2
      code = code*2 + ((reservoir >> remaining) & 1)
    value

  private def nibble(base: Int): Int =
    var path = 1
    while path < 16 do path = 2*path + symbol(base+path-1)
    path & 15

  private def promote(order: Array[Int],x: Int): Unit =
    var i = 0
    while order(i) != x do i += 1
    if i > 0 then
      System.arraycopy(order,0,order,1,i)
      order(0) = x

  private def pixel(): Int =
    val mask = (1 << depth)-1
    val a = (history >> (if depth == 2 then 2 else 0)).toInt & mask
    val b = (history >> (7*depth)).toInt & mask
    val c = (history >> (8*depth)).toInt & mask
    val neighbors =
      if a == b then (if b == c then 0 else 1)
      else if b == c then 2
      else if a == c then 3
      else 4

    val rank = if depth == 2 then
      val high = symbol(neighbors)
      high*2 + symbol(5+2*neighbors+high)
    else
      val top = symbol(0)
      val prefix = 2*top + symbol(1+top)
      val ctx = if top == 0 then 3+neighbors+prefix*5 else 11+prefix
      val third = symbol(ctx)
      4*prefix + 2*third + symbol(last(ctx)+third)

    promote(recent,a)
    System.arraycopy(recent,0,candidates,0,mask+1)
    promote(candidates,c)
    promote(candidates,b)
    promote(candidates,a)
    val p = candidates(rank)
    history = (history << depth) | p.toLong
    p

  /** Return plane bytes in ascending output order, low byte first. */
  def row(): Int =
    if mode == 0 then
      val delta = (nibble(0) << 4) | nibble(15)
      val value = delta ^ ((history.toInt >>> 8) & 255)
      history = (history << 8) | value.toLong
      value
    else
      var x, result = 0
      while x < 8 do
        val p = pixel()
        var i = 0
        while i < depth do
          val bit = (p >> (depth-1-i)) & 1
          result |= bit << (8*i + 7-x)
          i += 1
        x += 1
      result

private object Spc7110Decoder:
  // Probability states and transitions from Fullsnes, SPC7110 Decompression Algorithm.
  val prob = Array(90,37,17,8,3,1,90,63,44,32,23,17,12,9,7,5,4,3,2,
    90,72,58,46,38,31,25,21,17,14,11,9,8,7,5,4,4,3,2,2,88,77,67,59,52,46,41,37,86,79,71,65,60,55)
  val rare = Array(1,6,8,10,12,15,7,19,21,22,23,25,26,28,29,31,32,34,35,
    20,39,40,42,44,45,46,25,26,26,27,28,29,30,31,33,33,34,35,36,39,47,48,49,50,51,44,45,47,47,48,49,50,51)
  val usual = Array.tabulate(53) {
    case 5 | 18 | 38 => 5
    case 46 => 24
    case 52 => 43
    case i => i+1
  }
  val last = Array(0,0,0,15,17,19,21,23,25,25,25,25,25,27,29)
