package scsnes

import javafx.scene.image.WritableImage
import scala.util.Random

/** Original low resolution landscape for the empty cartridge screen. */
object Artwork:
  def horizon(): WritableImage =
    val w = 384
    val h = 256
    val out = new WritableImage(w,h)
    val writer = out.getPixelWriter
    val random = new Random(65)
    def put(x: Int,y: Int,c: Int): Unit =
      if x >= 0 && x < w && y >= 0 && y < h then writer.setArgb(x,y,c | 0xff000000)
    def gradient(a: Int,b: Int,t: Double): Int =
      def channel(s: Int) = ((((a >> s) & 255)*(1-t) + ((b >> s) & 255)*t).toInt << s)
      channel(0) | channel(8) | channel(16)
    for y <- 0 until h do
      val c = if y < 120 then gradient(0x070c29,0x373080,y/120.0)
        else if y < 185 then gradient(0x373080,0xff9b81,(y-120)/65.0)
        else gradient(0x9460a4,0x111d53,(y-185)/71.0)
      for x <- 0 until w do put(x,y,c)
    for i <- 0 until 265 do
      val x = random.nextInt(w)
      val y = random.nextInt(166)
      if x < 84 || x > 300 || y < 48 then
        put(x,y,if i%6 == 0 then 0xccefff else 0x746ca5)
        if i%19 == 0 then
          for d <- -1 to 1 do
            put(x+d,y,0x90d6ef); put(x,y+d,0x90d6ef)
          put(x,y,0xffffff)
    for x <- -14 to 14; y <- -14 to 14 do
      if x*x+y*y < 192 && (x-6)*(x-6)+(y+5)*(y+5) > 150 then put(324+x,41+y,0xffe4b1)
    for (x,y,length) <- Seq((63,39,34),(113,24,13),(337,83,19)) do
      for j <- 0 until length do
        put(x+j,y-j/3,gradient(0xc1ffff,0x1c1b49,j.toDouble/length))
      put(x,y-1,0xadfdff); put(x,y+1,0xadfdff)
    for i <- 0 until 38 do
      val x = random.nextInt(w)
      val y = 148+random.nextInt(33)
      for j <- 0 until 6+random.nextInt(30) do put(x+j,y,0xe9879d)
    def pine(x: Int,y: Int,size: Int,c: Int): Unit =
      for i <- 0 until size do
        val width = (i*0.19*(0.44+(i%math.max(2,size/6)).toDouble/math.max(2,size/6))).toInt
        for j <- -width to width do put(x+j,y-size+i,c)
    for layer <- 0 to 2 do
      val c = Array(0x67467f,0x38336a,0x1b2048)(layer)
      var offset = 0.0
      for x <- 0 until w do
        offset = offset*0.93 + random.nextDouble()*2-1
        val ridge = (math.abs(x-192)/192.0)*(42-layer*6) + 6*math.sin(x*0.062+layer*2) + 3*math.sin(x*0.155+layer)
        val top = math.min(186, (176+layer*10-ridge+offset).toInt)
        for y <- top to 186 do put(x,y,c)
        if layer > 0 && x%3 == 0 && top < 184 then pine(x,top+2,2+random.nextInt(layer*5),c)
    for i <- 0 until 475 do
      val y = 187+random.nextInt(69)
      val x = random.nextInt(w)
      val color = if math.abs(x-192) < random.nextInt(48) && y < 225 then 0xea95ad
        else if i%2 == 0 then 0x45417b else 0x7663a2
      for j <- 0 to random.nextInt(11) do put(x+j,y,color)
    for side <- 0 to 1; i <- 0 until 176 do
      val x = if side == 0 then i else w-1-i
      val base = (181 + i*0.48 + 4*math.sin(i/10.0+side)).toInt
      val c = 0x0c112c
      for y <- base until h do put(x,y,c)
      if i%3 == 0 then pine(x,base+5,math.max(5,60-i/2+random.nextInt(40)),c)
    // A beacon overlooking the lake, with stepped light and a broken reflection.
    def bar(x: Int,y: Int,width: Int,height: Int,color: Int): Unit =
      for j <- 0 until height; i <- 0 until width do put(x+i,y+j,color)
    val ink = 0x101433
    for i <- -24 to 36 do
      val top = 179 + (math.abs(i)*0.48).toInt + random.nextInt(3)
      bar(294+i,top,1,193+(i+24)/5-top,ink)
    for j <- 0 until 36 do
      val r = 5+j/10
      val color = if j%20 < 9 then 0xff707b else 0xffe1bb
      bar(294-r,145+j,2*r+1,1,ink)
      bar(295-r,145+j,r,1,color)
      bar(295,145+j,r-1,1,if j%20 < 9 then 0xa43868 else 0x8e75a3)
    for y <- Seq(150,164,176) do bar(291,y,2,4,ink)
    bar(286,142,17,3,ink)
    bar(288,133,13,9,ink)
    bar(289,134,11,7,0xff985e)
    bar(291,135,7,5,0xffed94)
    bar(293,136,3,3,0xffffed)
    for i <- 0 to 6 do bar(294-i,126+i,1+2*i,1,if i<5 then 0xff6976 else ink)
    bar(294,122,1,5,ink)
    for j <- 0 until 46 do
      val x = 287-j
      for y <- 137-j/9 to 137+j/9 do
        val t = 0.62*(1-j/46.0)
        put(x,y,gradient(out.getPixelReader.getArgb(x,y),0xffdf83,t))
    for j <- 0 until 29 do
      val y = 195+random.nextInt(22)
      bar(268-(y-195)+random.nextInt(8),y,2+random.nextInt(6),1,0xffb382)
    for i <- 0 until 56 do
      val x = random.nextInt(92)
      put(if i%2==0 then x else w-1-x,205+random.nextInt(51),if i%3==0 then 0xffc978 else 0x685588)
    for y <- 208 until h; x <- 0 until w do
      val t = (y-208)/48.0
      put(x,y,gradient(out.getPixelReader.getArgb(x,y),0x090d23,t*t*0.95))
    out

  def title(): WritableImage =
    val letters = Map(
      'S' -> Seq("01111","11000","11000","01110","00011","00011","11110"),
      'C' -> Seq("01111","11000","11000","11000","11000","11000","01111"),
      '-' -> Seq("000","000","000","111","000","000","000"),
      'N' -> Seq("11001","11101","11101","10111","10111","10011","10011"),
      'E' -> Seq("11111","11000","11000","11110","11000","11000","11111"))
    val img = new WritableImage(119,25)
    for shadow <- Seq(4,2,0) do
      var pos = 0
      for ch <- "SC-SNES" do
        val pattern = letters(ch)
        for y <- 0 until 21; x <- 0 until pattern.head.length*3 if pattern(y/3)(x/3) == '1' do
          val color = if shadow == 4 then 0x311c5f else if shadow == 2 then 0x5962c6
            else if ch == '-' then 0xffb495 else if y < 11 then 0xf5fbff else 0x9df1e1
          img.getPixelWriter.setArgb(pos+x+(20-y)/7,y+shadow,color | 0xff000000)
        pos += (pattern.head.length+1)*3
    img

  def icon(size: Int): WritableImage =
    val icon = new WritableImage(size,size)
    for y <- 0 until size; x <- 0 until size do
      icon.getPixelWriter.setArgb(x,y,Brand.argb(x,y,size))
    icon
