package org.bruchez.olivier.xblast.server

class AddressLimiterSuite extends munit.FunSuite:

  test("an address has a few connections at the same time, the others are not touched") {
    val limiter = new AddressLimiter(maxOpen = 2, maxNewPerMinute = 100, () => 0)
    for _ <- 0 until 2 do
      assert(limiter.allow("10.0.0.1"))
      assert(limiter.opened("10.0.0.1"))
    assert(!limiter.allow("10.0.0.1"))
    assert(!limiter.opened("10.0.0.1"))
    assert(limiter.allow("10.0.0.2"))
    assert(limiter.opened("10.0.0.2"))
    limiter.closed("10.0.0.1")
    assert(limiter.allow("10.0.0.1"))
    assert(limiter.opened("10.0.0.1"))
    // closing more than what is open does nothing wrong
    for _ <- 0 until 5 do limiter.closed("10.0.0.1")
    limiter.closed("10.0.0.9")
    assert(limiter.opened("10.0.0.1"))
  }

  test("an address asks for a few connections per minute; the questions count too") {
    var time = 0L
    val limiter = new AddressLimiter(maxOpen = 100, maxNewPerMinute = 3, () => time)
    for _ <- 0 until 3 do assert(limiter.allow("10.0.0.1"))
    assert(!limiter.allow("10.0.0.1"))
    time = 59000
    assert(!limiter.allow("10.0.0.1"))
    assert(limiter.allow("10.0.0.2"))
    // the minute is over
    time = 60000
    assert(limiter.allow("10.0.0.1"))
  }

  test("the addresses are forgotten, and the table has an end") {
    var time = 0L
    val limiter = new AddressLimiter(maxOpen = 2, maxNewPerMinute = 3, () => time)
    for i <- 0 until AddressLimiter.MaxKnown do assert(limiter.allow(s"a$i"))
    assertEquals(limiter.known, AddressLimiter.MaxKnown)
    // full: an address that is not known must wait, one that is known goes on
    assert(!limiter.allow("new"))
    assert(limiter.allow("a5"))
    time = AddressLimiter.Minute
    assert(limiter.allow("new"))
    assertEquals(limiter.known, 1)
    assert(limiter.opened("new"))
    limiter.closed("new")
    time = 2 * AddressLimiter.Minute
    assert(limiter.allow("other"))
    assert(limiter.known <= 2)
  }
