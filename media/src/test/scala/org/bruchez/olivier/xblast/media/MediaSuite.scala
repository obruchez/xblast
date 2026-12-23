package org.bruchez.olivier.xblast.media

/** Runs on the JVM and in JavaScript: a few image files, read and coloured like the original does
  * (the test of all the files is in `fidelity`).
  */
class MediaSuite extends munit.FunSuite:

  test("a few image files: the same pixels as the original") {
    assertEquals(MediaReference.files.length, 10)
    for file <- MediaReference.files do
      val bytes = file.hex.grouped(2).map(Integer.parseInt(_, 16).toByte).toArray
      assertEquals(MediaCheck.line(file.kind, file.dir, file.name, bytes), file.expected)
  }

  test("a file that the original cannot read") {
    assert(MediaReference.files.exists(_.expected.endsWith(" FAIL")))
    assertEquals(Images.readPpm("P6\n# comment\n2 2\n255\n".getBytes("ISO-8859-1")), None)
    assertEquals(Images.readPpm("P6\n2 2\n255\nabc".getBytes("ISO-8859-1")), None)
    assertEquals(Images.readEpm("PQ\n1 1 255 1\nx".getBytes("ISO-8859-1")), None)
  }

  test("colours") {
    assertEquals(XbColor.parse("#ff8000"), XbColor(31, 16, 0))
    assertEquals(XbColor.parse("#FFFFFF"), XbColor.White)
    assertEquals(XbColor.parse("ff8000"), XbColor.Invalid)
    assertEquals(XbColor.parse("#ff80"), XbColor.Invalid)
    assertEquals(XbColor.parse(""), XbColor.Invalid)
    assertEquals(XbColor.css(XbColor.White), "#ffffff")
    assertEquals(XbColor.css(XbColor(31, 16, 0)), "#ff8400")
  }

  test("a mask: the first pixel of a byte is its lowest bit") {
    val bits =
      Images.readPbm(Array[Byte]('P', '4', '\n', '8', ' ', '2', '\n', 0x80.toByte, 0x01)).get
    assert(bits(0, 0))
    assert(!bits(7, 0))
    assert(bits(7, 1))
    assert(!bits(0, 1))
  }
