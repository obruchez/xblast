package org.bruchez.olivier.xblast.sim

/** rand() of the C library of Linux: the numbers below come from a C program in the image of the
  * oracle.
  */
class LibcRandSuite extends munit.FunSuite:

  private def first(seed: Int): Vector[Int] =
    val rand = new LibcRand(seed)
    Vector.fill(5)(rand.next())

  test("the same numbers as srand and rand of glibc") {
    assertEquals(first(1), Vector(1804289383, 846930886, 1681692777, 1714636915, 1957747793))
    assertEquals(first(12345), Vector(383100999, 858300821, 357768173, 455528251, 133005921))
    assertEquals(
      first(2000000011),
      Vector(1168217171, 1100812614, 1437075716, 1472331203, 1385475080)
    )
  }

  test("a number goes through a float before it is scaled") {
    // 1804289383 becomes 1804289408 as a float: 0.84018773... of 2^31
    assertEquals(new LibcRand(1).scaled(10), 8)
    assertEquals(new LibcRand(1).scaled(4), 3)
    assertEquals(new LibcRand(1).unit(), 0)
  }
