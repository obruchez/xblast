package org.bruchez.olivier.xblast.sim

class IniFileSuite extends munit.FunSuite:

  test("sections, names and values") {
    val file =
      IniFile.parse("junk=1\n  [info]\r\nname = The River \r\n key=a=b\n[map]\nrow00=BBB\n")
    assertEquals(file.sectionNames.toList, List("info", "map"))
    val info = file.section("info").get
    // the name is everything before "=": spaces are kept
    assertEquals(info.string("name "), Some("The River"))
    assertEquals(info.string(" key"), Some("a=b"))
    assertEquals(info.string("name"), None)
  }

  test("the last value of a name wins, also across two sections with the same name") {
    val file = IniFile.parse("[a]\nx=1\n[b]\ny=2\n[a]\nx=3\n")
    assertEquals(file.section("a").get.int("x"), Some(3))
  }

  test("numbers are read like sscanf does") {
    val section =
      IniFile.parse("[s]\na= 12abc\nb=abc\nc=3 -4\nd=3,4\ne=0.25x\nf=-7\n").section("s").get
    assertEquals(section.int("a"), Some(12))
    assertEquals(section.int("b"), None)
    assertEquals(section.pos("c"), Some((3, -4)))
    assertEquals(section.pos("d"), None)
    assertEquals(section.float("e"), Some(0.25))
    assertEquals(section.int("f"), Some(-7))
  }

  test("a table stops at the first name after the word") {
    // "stop" comes after "up" in the table of the original, so it is never found
    assertEquals(LevelConfig.bombDirTable.lookup("stop"), Conversion.Failure)
    assertEquals(LevelConfig.bombDirTable.lookup("left"), Conversion.Okay(Dir.Left))
  }

  test("flags: unknown words stop the reading only when a name of the table comes after them") {
    val section = IniFile.parse("[s]\na=rc kick\nb=rc bogus kick\nc=rc zzz\n").section("s").get
    val table = LevelConfig.initFlagsTable
    assertEquals(section.flags("a", table), Conversion.Okay(PlayerFlags.LfRc | PlayerFlags.LfKick))
    assertEquals(section.flags("b", table), Conversion.Failure)
    assertEquals(section.flags("c", table), Conversion.Okay(PlayerFlags.LfRc))
    assertEquals(section.flags("d", table), Conversion.NoSuchEntry)
  }
