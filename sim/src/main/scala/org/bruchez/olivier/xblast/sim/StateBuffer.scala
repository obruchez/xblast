package org.bruchez.olivier.xblast.sim

/** The state of a game as a list of 32 bit numbers, in the order of the oracle.
  *
  * Two games are in the same state when their lists are the same. The hash is the one of the
  * oracle: FNV-1a, 64 bits, over the numbers as 4 bytes each, low byte first.
  */
final class StateBuffer:

  private var values = new Array[Int](2048)
  private var count = 0

  def put(value: Int): Unit =
    if count == values.length then values = java.util.Arrays.copyOf(values, 2 * count)
    values(count) = value
    count += 1

  def put(value: Boolean): Unit = put(if value then 1 else 0)

  /** The bits of the double: low word, then high word. */
  def putDouble(value: Double): Unit =
    val bits = java.lang.Double.doubleToRawLongBits(value)
    put(bits.toInt)
    put((bits >>> 32).toInt)

  def length: Int = count

  def toArray: Array[Int] = java.util.Arrays.copyOf(values, count)

  def hash: Long = StateBuffer.hash(values, count)

object StateBuffer:

  def hash(values: Array[Int]): Long = hash(values, values.length)

  def hash(values: Array[Int], count: Int): Long =
    var h = 0xcbf29ce484222325L
    var i = 0
    while i < count do
      val v = values(i)
      var b = 0
      while b < 4 do
        h ^= ((v >>> (8 * b)) & 0xff).toLong
        h *= 0x100000001b3L
        b += 1
      i += 1
    h

  /** The hash as 16 hexadecimal digits, like the oracle prints it. */
  def hex(hash: Long): String =
    val digits = java.lang.Long.toHexString(hash)
    "0" * (16 - digits.length) + digits
