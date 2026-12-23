package org.bruchez.olivier.xblast.sim

class XbColorSuite extends munit.FunSuite:

  test("colours") {
    assertEquals(XbColor.parse("#ff8000"), XbColor(31, 16, 0))
    assertEquals(XbColor.parse("#FFFFFF"), XbColor.White)
    assertEquals(XbColor.parse("ff8000"), XbColor.Invalid)
    assertEquals(XbColor.parse("#ff80"), XbColor.Invalid)
    assertEquals(XbColor.parse(""), XbColor.Invalid)
    assertEquals(XbColor.css(XbColor.White), "#ffffff")
    assertEquals(XbColor.css(XbColor(31, 16, 0)), "#ff8400")
  }
