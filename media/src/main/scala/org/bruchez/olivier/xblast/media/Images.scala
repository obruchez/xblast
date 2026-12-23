package org.bruchez.olivier.xblast.media

/** Pixels: 3 bytes each (red, green, blue), row by row. */
final class Rgb(val width: Int, val height: Int, val data: Array[Byte])

/** A mask, one bit per pixel, in the order of the original after it read a `.pbm` file: row by row,
  * the first pixel of a byte in its lowest bit.
  */
final class Bits(val width: Int, val height: Int, val data: Array[Byte]):

  private val stride = (width + 7) / 8

  /** Is the pixel part of the picture? */
  def apply(x: Int, y: Int): Boolean =
    (data(y * stride + (x >> 3)) & (1 << (x & 7))) != 0

/** The layers of an `.epm` file: `depth` pictures of one byte per pixel, one after the other. Each
  * layer says how much of one colour a pixel gets.
  */
final class Layers(val width: Int, val height: Int, val depth: Int, val data: Array[Byte])

/** Reads the image files of the original, like util.c does: a file that the original cannot read
  * gives `None` here too.
  */
object Images:

  /** The header of a file, read like `fscanf` does. */
  final private class Scanner(bytes: Array[Byte]):
    var pos = 0

    private def isSpace(b: Int): Boolean = b == ' ' || (b >= '\t' && b <= '\r')
    private def isDigit(b: Int): Boolean = b >= '0' && b <= '9'
    private def at(i: Int): Int = if i < bytes.length then bytes(i) & 0xff else -1

    private def skipSpace(): Unit = while isSpace(at(pos)) do pos += 1

    /** `%s` */
    def word(): Option[String] =
      skipSpace()
      val start = pos
      while at(pos) >= 0 && !isSpace(at(pos)) do pos += 1
      if pos == start then None else Some(new String(bytes, start, pos - start, "ISO-8859-1"))

    /** `%d`. When there is no number, the sign that was read is lost, like in the C library. */
    def int(): Option[Int] =
      skipSpace()
      var negative = false
      if at(pos) == '+' || at(pos) == '-' then
        negative = at(pos) == '-'
        pos += 1
      if !isDigit(at(pos)) then None
      else
        var value = 0L
        while isDigit(at(pos)) do
          value = math.min(value * 10 + (at(pos) - '0'), Int.MaxValue.toLong + 1)
          pos += 1
        Some((if negative then -value else value).toInt)

    /** `%*c` */
    def char(): Unit = if pos < bytes.length then pos += 1

    /** The `count` bytes that follow, if they are all there. */
    def take(count: Long): Option[Array[Byte]] =
      if count < 0 || count > bytes.length - pos then None
      else
        val out = java.util.Arrays.copyOfRange(bytes, pos, pos + count.toInt)
        pos += count.toInt
        Some(out)

    def rest: Int = bytes.length - pos

  /** ReadPpmFile */
  def readPpm(bytes: Array[Byte]): Option[Rgb] =
    val in = new Scanner(bytes)
    for
      _ <- in.word()
      width <- in.int()
      height <- in.int()
      // "%*d%*c": the highest value and the end of the line
      _ = if in.int().isDefined then in.char()
      data <- in.take(3L * width * height)
    yield new Rgb(width, height, data)

  /** ReadPbmFile. The original reads the header of a `.pbm` file like the one of a `.ppm` file, and
    * looks for a third number that is not there: it does no harm, unless the pixels start with
    * white space or a digit.
    */
  def readPbm(bytes: Array[Byte]): Option[Bits] =
    val in = new Scanner(bytes)
    for
      _ <- in.word()
      width <- in.int()
      height <- in.int()
      _ = if in.int().isDefined then in.char()
      data <- in.take((width.toLong * height + 7) / 8)
    yield
      // PbmSwapBits: the first pixel of a byte goes from the highest bit to the lowest
      var i = 0
      while i < data.length do
        data(i) = (Integer.reverse(data(i) & 0xff) >>> 24).toByte
        i += 1
      new Bits(width, height, data)

  /** ReadEpmFile: plain (`PX`), or with its runs of zeros packed (`PZ`). */
  def readEpm(bytes: Array[Byte]): Option[Layers] =
    val in = new Scanner(bytes)
    for
      magic <- in.word()
      width <- in.int()
      height <- in.int()
      _ <- in.int()
      depth <- in.int()
      _ = in.char()
      size = depth.toLong * width * height
      if size >= 0 && size <= Int.MaxValue
      data <- magic match
        case "PX" => in.take(size)
        case "PZ" => unpack(in, size.toInt)
        case _    => None
    yield new Layers(width, height, depth, data)

  private def unpack(in: Scanner, size: Int): Option[Array[Byte]] =
    // the original reads twice the size of the picture at most
    val count = math.min(in.rest.toLong, 2L * size).toInt
    if count == 0 then None
    else
      val buf = in.take(count).get
      val out = new Array[Byte](size)
      def at(i: Int): Int = if i < count then buf(i) & 0xff else 0
      var i = 0
      var j = 0
      while i < count do
        if buf(i) != 0 then
          if j < size then out(j) = buf(i)
          j += 1
        else
          // a zero, then the length of the run: 255 means that more follows
          var zeros = 0
          var more = true
          while more do
            i += 1
            zeros += at(i)
            more = at(i) == 255 && i < count
          j += zeros
        i += 1
      Some(out)
