package org.bruchez.olivier.xblast.sim

/** rand() of the C library of Linux (glibc, its default generator of type 3). The bots of the
  * original use it, so the same seed must give the same numbers here.
  */
final class LibcRand(seed: Int):

  // the 31 last words, and where the next one goes
  private val r = new Array[Int](34)
  private var at = 0

  locally {
    val table = new Array[Int](344)
    table(0) = if seed == 0 then 1 else seed
    var i = 1
    while i < 31 do
      val hi = table(i - 1) / 127773
      val lo = table(i - 1) % 127773
      var word = 16807 * lo - 2836 * hi
      if word < 0 then word += 2147483647
      table(i) = word
      i += 1
    while i < 34 do
      table(i) = table(i - 31)
      i += 1
    // the first 310 numbers are thrown away
    while i < 344 do
      table(i) = table(i - 31) + table(i - 3)
      i += 1
    // keep the last 34 words, oldest first
    i = 0
    while i < 34 do
      r(i) = table(310 + i)
      i += 1
  }

  /** rand(): from 0 to 2^31 - 1. */
  def next(): Int =
    // word(n) = word(n - 31) + word(n - 3); r is a ring of 34 words
    val word = r((at + 3) % 34) + r((at + 31) % 34)
    r(at) = word
    at = (at + 1) % 34
    word >>> 1

  /** (int) (((float) rand () / (RAND_MAX + 1.0)) * n): the number goes through a float, so it loses
    * its low bits, and the result can be n itself.
    */
  def scaled(n: Int): Int = (next().toFloat.toDouble / 2147483648.0 * n).toInt

  /** (int) ((float) rand () / (RAND_MAX + 1.0)): 0, or 1 for the very last numbers. */
  def unit(): Int = (next().toFloat.toDouble / 2147483648.0).toInt
