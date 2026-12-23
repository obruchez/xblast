package org.bruchez.olivier.xblast.media

class PackSuite extends munit.FunSuite:

  test("a pack gives its files back") {
    val files = Vector(
      "block/wall.ppm" -> Array[Byte](1, 2, 3),
      "empty" -> Array.empty[Byte],
      "sprite/é.epm" -> Array[Byte](-1, 0, 127, -128)
    )
    val pack = Pack.read(Pack.write(files)).get
    assertEquals(pack.names, files.map(_._1))
    for (name, data) <- files do assertEquals(pack.file(name).get.toVector, data.toVector)
    assertEquals(pack.file("other"), None)
  }

  test("bytes that are not a whole pack") {
    val bytes = Pack.write(Vector("a" -> Array[Byte](1, 2, 3)))
    assert(Pack.read(bytes.dropRight(1)).isEmpty)
    assert(Pack.read(bytes :+ 0.toByte).isEmpty)
    assert(Pack.read(bytes.take(10)).isEmpty)
    assert(Pack.read("not a pack at all".getBytes("UTF-8")).isEmpty)
  }

  test("the sounds: one file for each sound of the game, and where a mono sound goes") {
    assertEquals(SoundFiles.table.length, 56)
    assertEquals(SoundFiles.table(8), SoundFile("xb_expl", repeat = false, mono = true))
    assertEquals(SoundFiles.table(31), SoundFile("xb_whrl", repeat = true, mono = false))
    assertEquals(SoundFiles.gains(0), (-14 / 16.0, 1 / 16.0))
    assertEquals(SoundFiles.gains(7), (-7 / 16.0, 8 / 16.0))
  }
