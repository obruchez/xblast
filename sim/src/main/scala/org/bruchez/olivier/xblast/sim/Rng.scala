// From random.c of XBlast TNT 2.10.4, (C) by Oliver Vogel and the XBlast TNT team.
// GPL-2.0-or-later.
package org.bruchez.olivier.xblast.sim

/** The random number generator of the game.
  *
  * It is the generator of Marsaglia and Zaman ("Toward a Universal Random Number Generator", 1987).
  * All its values are multiples of 2^-24, so the results are the same on every machine with IEEE
  * doubles: the JVM, the browser and the C original.
  */
final class Rng:

  private val u = new Array[Double](97)
  private var c = 0.0
  private var i97 = 0
  private var j97 = 0

  /** The seed, as the original keeps it. Nothing changes it during a game. */
  private var gRand = 0

  private val Cd = 7654321.0 / 16777216.0
  private val Cm = 16777213.0 / 16777216.0

  /** RandomInitialise */
  private def initialise(ij0: Int, kl0: Int): Unit =
    val ij = if ij0 < 0 || ij0 > 31328 then 1802 else ij0
    val kl = if kl0 < 0 || kl0 > 30081 then 9373 else kl0
    var i = (ij / 177) % 177 + 2
    var j = (ij % 177) + 2
    var k = (kl / 169) % 178 + 1
    var l = kl % 169
    var ii = 0
    while ii < 97 do
      var s = 0.0
      var t = 0.5
      var jj = 0
      while jj < 24 do
        val m = (((i * j) % 179) * k) % 179
        i = j
        j = k
        k = m
        l = (53 * l + 1) % 169
        if (l * m % 64) >= 32 then s += t
        t *= 0.5
        jj += 1
      u(ii) = s
      ii += 1
    c = 362436.0 / 16777216.0
    i97 = 97
    j97 = 33

  /** RandomUniform */
  private def uniform(): Double =
    var uni = u(i97 - 1) - u(j97 - 1)
    if uni <= 0.0 then uni += 1.0
    u(i97 - 1) = uni
    i97 -= 1
    if i97 == 0 then i97 = 97
    j97 -= 1
    if j97 == 0 then j97 = 97
    c -= Cd
    if c < 0.0 then c += Cm
    uni -= c
    if uni < 0.0 then uni += 1.0
    uni

  /** SeedRandom. The seed is an unsigned 32 bit number. */
  def seed(seed: Int): Unit =
    gRand = seed
    initialise(
      Integer.remainderUnsigned(seed, 31328),
      Integer.divideUnsigned(seed, 313) % 30081
    )
    var i = 0
    while i < 100 do
      number(100)
      i += 1

  /** GameRandomNumber: a number from 0 to max - 1. */
  def number(max: Int): Int = (uniform() * max).toInt

  /** The state, as the oracle writes it. */
  private[sim] def dump(out: StateBuffer): Unit =
    out.put(gRand)
    out.put(i97)
    out.put(j97)
    out.putDouble(c)
    var k = 0
    while k < 97 do
      out.putDouble(u(k))
      k += 1

object Rng:

  /** A generator seeded like the original does at the start of a level. */
  def seeded(seed: Int): Rng =
    val rng = new Rng
    rng.seed(seed)
    rng

  /** The generator as RandomInitialise leaves it, without the 100 numbers thrown away by
    * SeedRandom. Only for the reference values of Marsaglia and Zaman.
    */
  private[sim] def raw(ij: Int, kl: Int): Rng =
    val rng = new Rng
    rng.initialise(ij, kl)
    rng

  /** The next number of the raw generator, times 2^24. */
  private[sim] def nextRaw(rng: Rng): Double = rng.uniform() * 16777216.0
