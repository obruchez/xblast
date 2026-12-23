package org.bruchez.olivier.xblast.media

/** A colour of the original: 5 bits each of red, green and blue in an `Int` (color.h). */
object XbColor:

  val Invalid = 0xffff
  val Black = 0x0000
  val White = 0x7fff

  def apply(red: Int, green: Int, blue: Int): Int =
    ((red & 0x1f) << 10) | ((green & 0x1f) << 5) | (blue & 0x1f)

  def red(color: Int): Int = (color >> 10) & 0x1f
  def green(color: Int): Int = (color >> 5) & 0x1f
  def blue(color: Int): Int = color & 0x1f

  val Red: Int = XbColor(31, 0, 0)
  val Green: Int = XbColor(0, 31, 0)
  val Blue: Int = XbColor(0, 0, 31)
  val DarkBlue: Int = XbColor(0, 0, 17)
  val DarkSeaGreen: Int = XbColor(17, 23, 17)
  val DarkSlateGray4: Int = XbColor(10, 17, 17)
  val DeepPink: Int = XbColor(31, 2, 18)
  val FireBrick1: Int = XbColor(31, 6, 6)
  val ForestGreen: Int = XbColor(4, 17, 4)
  val Gold: Int = XbColor(31, 26, 0)
  val Gray25: Int = XbColor(8, 8, 8)
  val Gray75: Int = XbColor(24, 24, 24)
  val GreenYellow: Int = XbColor(21, 31, 5)
  val IndianRed: Int = XbColor(25, 11, 11)
  val LightGoldenrod: Int = XbColor(29, 27, 16)
  val LightSalmon: Int = XbColor(31, 20, 15)
  val LightSteelBlue: Int = XbColor(22, 24, 27)
  val LightYellow: Int = XbColor(31, 31, 28)
  val MidnightBlue: Int = XbColor(3, 3, 14)
  val NavyBlue: Int = XbColor(0, 0, 16)
  val Orange: Int = XbColor(31, 20, 0)
  val OrangeRed: Int = XbColor(31, 8, 0)
  val Orchid: Int = XbColor(27, 14, 26)
  val RoyalBlue: Int = XbColor(8, 13, 28)
  val SaddleBrown: Int = XbColor(17, 8, 2)
  val SpringGreen: Int = XbColor(0, 31, 15)
  val Tan: Int = XbColor(26, 22, 17)
  val Turquoise: Int = XbColor(8, 28, 21)
  val Yellow: Int = XbColor(31, 31, 0)

  /** StringToColor: `#rrggbb`, as `sscanf` reads it with `%c%2x%2x%2x`. `Invalid` when the text is
    * not a colour.
    */
  def parse(text: String): Int =
    if text.isEmpty then return Invalid
    var pos = 1
    val parts = new Array[Int](3)
    var i = 0
    while i < 3 do
      // %2x: white space, then one or two hexadecimal digits
      while pos < text.length && isSpace(text.charAt(pos)) do pos += 1
      var value = 0
      var digits = 0
      while digits < 2 && pos < text.length && Character.digit(text.charAt(pos), 16) >= 0 do
        value = value * 16 + Character.digit(text.charAt(pos), 16)
        pos += 1
        digits += 1
      if digits == 0 then return Invalid
      parts(i) = value
      i += 1
    if text.charAt(0) != '#' then Invalid
    else XbColor(parts(0) >> 3, parts(1) >> 3, parts(2) >> 3)

  private def isSpace(c: Char): Boolean = c == ' ' || (c >= '\t' && c <= '\r')

  /** The colour for a canvas: `#rrggbb`, each channel on 8 bits like the X11 display of the
    * original gives it (5 bits repeated).
    */
  def css(color: Int): String =
    def wide(v: Int): Int = (v << 3) | (v >> 2)
    f"#${wide(red(color))}%02x${wide(green(color))}%02x${wide(blue(color))}%02x"
