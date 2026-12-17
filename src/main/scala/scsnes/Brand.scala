package scsnes

/** Master 16-by-16 cartridge glyph shared by the taskbar and web assets. */
object Brand:
  private val glyph = Vector(
    "...##########...",
    ".##############.",
    ".##wwwwwwwwww##.",
    "##wtttttttttts##",
    "##wtttttttttts##",
    "##wtppppppppts##",
    "##wtppwwwwwpts##",
    "##wtpwwpppppts##",
    "##wtppwwwwppts##",
    "##wtpppppwwpts##",
    "##wtpwwwwwppts##",
    "##wtttttttttts##",
    "##tsssssssssss##",
    ".###gggggggg###.",
    ".##############.",
    "...##########...")
  private val palette = Map('.' -> 0,'#' -> 0xff191c3c,'w' -> 0xfff2fcff,
    't' -> 0xff80f3d6,'s' -> 0xff3eb7b6,'p' -> 0xff5146a3,'g' -> 0xffffb58e)
  private val pixels = glyph.map(_.map(palette))
  def argb(x: Int,y: Int,size: Int): Int = pixels(y*16/size)(x*16/size)
