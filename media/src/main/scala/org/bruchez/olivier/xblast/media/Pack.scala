package org.bruchez.olivier.xblast.media

import java.nio.charset.StandardCharsets.UTF_8

/** Many files in one, for the browser: one request instead of a thousand.
  *
  * Format: the 8 bytes `XBPACK1\n`, the number of files (4 bytes, big endian), then for each file
  * the length of its name (2 bytes), its name (UTF-8) and its size (4 bytes), then the contents of
  * all the files, one after the other.
  */
final class Pack private (
    bytes: Array[Byte],
    index: Map[String, (Int, Int)],
    val names: Vector[String]
):

  /** The bytes of a file, if it is there. */
  def file(name: String): Option[Array[Byte]] =
    index.get(name).map((start, size) => java.util.Arrays.copyOfRange(bytes, start, start + size))

object Pack:

  private val Magic = "XBPACK1\n".getBytes(UTF_8)

  def write(files: Seq[(String, Array[Byte])]): Array[Byte] =
    val out = new java.io.ByteArrayOutputStream
    def u16(v: Int): Unit =
      out.write(v >> 8)
      out.write(v)
    def u32(v: Int): Unit =
      u16(v >>> 16)
      u16(v & 0xffff)
    out.write(Magic)
    u32(files.length)
    for (name, data) <- files do
      val encoded = name.getBytes(UTF_8)
      require(encoded.length < 0x10000, name)
      u16(encoded.length)
      out.write(encoded)
      u32(data.length)
    for (_, data) <- files do out.write(data)
    out.toByteArray

  /** Reads a pack; `None` when the bytes are not a whole pack. */
  def read(bytes: Array[Byte]): Option[Pack] =
    var pos = 0
    def u8(): Int =
      pos += 1
      bytes(pos - 1) & 0xff
    def u16(): Int = (u8() << 8) | u8()
    def u32(): Int = (u16() << 16) | u16()
    try
      if bytes.length < Magic.length + 4 || !bytes.startsWith(Magic) then None
      else
        pos = Magic.length
        val count = u32()
        val entries = Vector.fill(count) {
          val length = u16()
          val name = new String(bytes, pos, length, UTF_8)
          pos += length
          name -> u32()
        }
        var start = pos
        val index = entries.map { (name, size) =>
          val at = start
          start += size
          name -> (at, size)
        }
        if entries.exists(_._2 < 0) || start != bytes.length then None
        else Some(new Pack(bytes, index.toMap, entries.map(_._1)))
    catch case _: IndexOutOfBoundsException => None
