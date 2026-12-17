package scsnes

import java.awt.image.BufferedImage
import java.nio.{ByteBuffer,ByteOrder}
import java.nio.file.{Files,Path}
import javax.imageio.ImageIO

/** Compile the app glyph to standard Windows DIB icon entries and PNGs. */
object ExportIcons:
  private val assets = Path.of("assets")
  private def dib(n: Int): Array[Byte] =
    val stride = (n+31)/32*4
    val bytes = n*(4*n + stride)
    val b = ByteBuffer.allocate(40+bytes).order(ByteOrder.LITTLE_ENDIAN)
    b.putInt(40).putInt(n).putInt(2*n).putShort(1).putShort(32)
    b.putInt(0).putInt(bytes).position(40)
    for y <- (0 until n).reverse; x <- 0 until n do b.putInt(Brand.argb(x,y,n))
    for y <- (0 until n).reverse; i <- 0 until stride do
      var mask = 0
      for j <- 0 until 8 do
        val x = 8*i+j
        if x < n && Brand.argb(x,y,n) == 0 then mask |= 128 >> j
      b.put(mask.toByte)
    b.array()

  private def ico(name: String,sizes: Int*): Unit =
    val images = sizes.map(dib)
    var pos = 6+16*sizes.length
    val b = ByteBuffer.allocate(pos+images.map(_.length).sum).order(ByteOrder.LITTLE_ENDIAN)
    b.putShort(0).putShort(1).putShort(sizes.length.toShort)
    for (n,image) <- sizes.zip(images) do
      b.put(n.toByte).put(n.toByte).putShort(0).putShort(1).putShort(32).putInt(image.length).putInt(pos)
      pos += image.length
    images.foreach(arr => b.put(arr))
    Files.write(assets.resolve(name),b.array())

  def main(args: Array[String]): Unit =
    Files.createDirectories(assets)
    ico("favicon.ico",16,32,48)
    ico("sc-snes.ico",16,24,32,48,64,128,256)
    for (n,name) <- Seq(32 -> "favicon",180 -> "apple-touch-icon",192 -> "icon-192",512 -> "icon-512") do
      val img = new BufferedImage(n,n,BufferedImage.TYPE_INT_ARGB)
      for y <- 0 until n; x <- 0 until n do
        val c = Brand.argb(x,y,n)
        img.setRGB(x,y,if n == 180 && c == 0 then 0xff191c3c else c)
      ImageIO.write(img,"png",assets.resolve(name+".png").toFile)
