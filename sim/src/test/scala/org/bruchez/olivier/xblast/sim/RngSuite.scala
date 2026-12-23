package org.bruchez.olivier.xblast.sim

class RngSuite extends munit.FunSuite:

  // the check of Marsaglia and Zaman, quoted in random.c of the original
  test("reference values of the generator") {
    val rng = Rng.raw(1802, 9373)
    (1 to 20000).foreach(_ => Rng.nextRaw(rng))
    val next = Vector.fill(6)(Rng.nextRaw(rng))
    assertEquals(next, Vector(6533892.0, 14220222.0, 7275067.0, 6172232.0, 8354498.0, 10633180.0))
  }

  test("numbers stay below the limit") {
    val rng = Rng.seeded(12345)
    (1 to 10000).foreach { _ =>
      val n = rng.number(64)
      assert(n >= 0 && n < 64)
    }
  }
