package scsnes

import java.io.{ByteArrayOutputStream,InputStream}
import java.nio.file.{Files,Path}
import java.util.Locale
import java.util.zip.{CRC32,ZipEntry,ZipFile}
import scala.jdk.CollectionConverters.*
import scala.util.Using

/** Cartridge containers. ZIP members are read in memory and never
  * interpreted as filesystem paths. Numbered parts are scoped to one stem. */
private[scsnes] object RomFiles:
  val limit = 8*1024*1024
  private val suffixes = List(".smc",".sfc",".fig",".swc",".st",".bs",".gb",".sgb",".1")
  private def lower(s: String) = s.toLowerCase(Locale.ROOT)
  private def readOne(input: => InputStream,remaining: Int): Array[Byte] =
    val bytes = Using.resource(input)(_.readNBytes(remaining+513))
    require(bytes.length <= remaining+512,"ROM > 8 MiB")
    bytes

  final class MissingPart(val name: String) extends IllegalArgumentException(name)

  private def join(stem: String,part: Int => Option[Int => Array[Byte]]): Array[Byte] =
    val out = new ByteArrayOutputStream
    var missing = 0
    for index <- 1 to 9 do
      part(index) match
        case None => if missing == 0 then missing = index
        case Some(load) =>
          if missing != 0 then throw new MissingPart(stem+missing)
          val data = load(limit-out.size)
          val header = if data.length%1024 == 512 then 512 else 0
          val length = data.length-header
          require(length >= 1024 && length%1024 == 0 && out.size+length <= limit,"ROM part size")
          out.write(data,header,length)
    if missing == 1 || missing == 2 then throw new MissingPart(stem+missing)
    out.toByteArray

  private def archive(zip: ZipFile): (Array[Byte],String) =
    def member(entry: ZipEntry,remaining: Int): Array[Byte] =
      val data = readOne(zip.getInputStream(entry),remaining)
      val crc = new CRC32
      crc.update(data)
      require(entry.getSize == data.length && entry.getCrc == crc.getValue,"ZIP CRC")
      data
    val first = zip.entries.asScala.find { entry =>
      !entry.isDirectory && suffixes.exists(lower(entry.getName).endsWith)
    }.getOrElse(throw new IllegalArgumentException("ZIP"))
    val name = lower(first.getName)
    if !name.endsWith(".1") then (member(first,limit),name)
    else
      val stem = name.dropRight(1)
      val parts = scala.collection.mutable.Map.empty[Int,ZipEntry]
      for entry <- zip.entries.asScala if !entry.isDirectory do
        val key = lower(entry.getName)
        if key.length == name.length && key.startsWith(stem) && key.last >= '1' && key.last <= '9' then
          require(parts.put(key.last-'0',entry).isEmpty,"Duplicate ROM part")
      val data = join(stem,i => parts.get(i).map(e => remaining => member(e,remaining)))
      (data,name)

  def read(file: Path): (Array[Byte],String) =
    val leaf = file.getFileName.toString
    val name = lower(leaf)
    if name.endsWith(".zip") then Using.resource(new ZipFile(file.toFile))(archive)
    else if name.endsWith(".1") then
      val stem = leaf.dropRight(1)
      val data = join(stem,i =>
        val path = file.resolveSibling(stem+i)
        Option.when(Files.isRegularFile(path))(remaining => readOne(Files.newInputStream(path),remaining)))
      (data,name)
    else (readOne(Files.newInputStream(file),limit),name)
