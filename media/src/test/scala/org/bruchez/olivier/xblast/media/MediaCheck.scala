package org.bruchez.olivier.xblast.media

import org.bruchez.olivier.xblast.sim.XbColor

/** Says about an image file what the oracle says about it (oracle/src/media.c): the same line, if
  * the Scala code reads the file like the original.
  */
object MediaCheck:

  // the colours of media.c
  private val CchColors = Vector(
    (XbColor.Black, XbColor(31, 20, 0), XbColor(8, 13, 28)),
    (XbColor(17, 8, 2), XbColor(4, 17, 4), XbColor.White)
  )

  private val EpmColors = Vector(
    Vector(
      XbColor(31, 0, 0),
      XbColor(31, 20, 15),
      XbColor(8, 13, 28),
      XbColor(31, 31, 0),
      XbColor(4, 17, 4),
      XbColor(24, 24, 24),
      XbColor.White
    ),
    Vector(
      XbColor(0, 0, 17),
      XbColor(26, 22, 17),
      XbColor(31, 2, 18),
      XbColor(0, 31, 15),
      XbColor(31, 26, 0),
      XbColor(10, 17, 17),
      XbColor(31, 31, 28)
    )
  )

  /** FNV-1a 64 of the bytes, as 16 hexadecimal digits. */
  def hash(bytes: Array[Byte]): String =
    var h = 0xcbf29ce484222325L
    var i = 0
    while i < bytes.length do
      h ^= (bytes(i) & 0xff).toLong
      h *= 0x100000001b3L
      i += 1
    val text = java.lang.Long.toHexString(h)
    "0" * (16 - text.length) + text

  /** The line of oracle/media.sums for this file. */
  def line(kind: String, dir: String, name: String, bytes: Array[Byte]): String =
    val result = kind match
      case "ppm" =>
        Images.readPpm(bytes).map { image =>
          val recoloured =
            CchColors.map((fg, bg, add) => hash(Colouring.cch(image, fg, bg, add).data))
          s"${image.width} ${image.height} ${hash(image.data)} ${recoloured.mkString(" ")}"
        }
      case "pbm" =>
        Images.readPbm(bytes).map(bits => s"${bits.width} ${bits.height} ${hash(bits.data)}")
      case "epm" =>
        Images.readEpm(bytes).map { layers =>
          val coloured = EpmColors.map { colors =>
            hash(Colouring.epm(layers, Vector.tabulate(layers.depth)(i => colors(i % 7))).data)
          }
          s"${layers.width} ${layers.height} ${layers.depth} ${hash(layers.data)} " +
            coloured.mkString(" ")
        }
    s"$kind $dir $name ${result.getOrElse("FAIL")}"
