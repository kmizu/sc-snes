package scsnes

import java.nio.file.{Files,Path}
import javax.sound.sampled.{AudioFormat,AudioInputStream,AudioSystem}
import scala.util.control.NonFatal

/** Local recording of the analogue broadcast, clocked by the SNES output.
  * A station continues to play while the console mutes its radio input. */
private[scsnes] final class SoundLink(file: Path) extends AutoCloseable:
  private val buffer = new Array[Byte](8192)
  private var position, end = 0
  private var stream: AudioInputStream = null
  if Files.isRegularFile(file) then
    try
      stream = AudioSystem.getAudioInputStream(file.toFile)
      val format = new AudioFormat(32000f,16,2,true,false)
      if !format.matches(stream.getFormat) then
        stream = AudioSystem.getAudioInputStream(format,stream)
    catch case NonFatal(e) =>
      System.err.println(s"SoundLink: ${e.getMessage}")
      close()

  override def close(): Unit =
    if stream != null then
      try stream.close()
      catch case NonFatal(_) => ()
      stream = null

  def mix(pcm: Array[Byte],start: Int,until: Int,muted: Boolean): Unit =
    var out = start*4
    while stream != null && out < until*4 do
      if position == end then
        position = 0
        try end = stream.read(buffer)
        catch case NonFatal(_) => end = -1
        if end <= 0 then
          close()
          return
      val size = (end-position).min(until*4-out)
      if !muted then
        var i = 0
        while i < size do
          val a = (pcm(out+i) & 255) | (pcm(out+i+1) << 8)
          val b = (buffer(position+i) & 255) | (buffer(position+i+1) << 8)
          val total = (a+b).max(-32768).min(32767)
          pcm(out+i) = total.toByte
          pcm(out+i+1) = (total >> 8).toByte
          i += 2
      position += size
      out += size
