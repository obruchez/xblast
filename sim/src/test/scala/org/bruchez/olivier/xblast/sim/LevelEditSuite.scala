package org.bruchez.olivier.xblast.sim

class LevelEditSuite extends munit.FunSuite:
  import LevelEdit.*

  test("the empty level can be played") {
    assertEquals(problems(Empty), Vector.empty)
    val level = LevelConfig.parse(Empty).toOption.get
    assertEquals(level.name, "New level")
    assertEquals(level.startPositions.length, 6)
    assertEquals(level.rows(1), "B_____________B")
  }

  test("a value is changed where it is, and the other lines stay") {
    val text = set(Empty, "info", "name", "Mine")
    assertEquals(value(text, "info", "name"), Some("Mine"))
    assertEquals(text.linesIterator.length, Empty.linesIterator.length)
    assertEquals(text.replace("name=Mine", "name=New level"), Empty)
    // nothing that could start a line of its own
    assertEquals(
      value(set(Empty, "info", "hint", " a\nb\r[map]\u0001 "), "info", "hint"),
      Some("ab[map]")
    )
  }

  test("a value that is not there is added at the end of its section") {
    val text = set(Empty, "player", "initVirus", "healthy")
    val lines = text.linesIterator.toVector
    assertEquals(lines(lines.indexOf("pos6=7 11") + 1), "initVirus=healthy")
    assertEquals(lines.length, Empty.linesIterator.length + 1)
    assertEquals(problems(text), Vector.empty)
    // an empty section, and a section that is not there
    assertEquals(
      value(set(Empty, "bombs", "default", "napalm"), "bombs", "default"),
      Some("napalm")
    )
    val more = set("[info]\nname=A", "other", "key", "1")
    assertEquals(more, "[info]\nname=A\n\n[other]\nkey=1\n")
    assertEquals(set("", "a", "b", "c"), "\n[a]\nb=c\n")
    // the last line of the file has no end
    assertEquals(set("[info]\nname=A", "info", "author", "B"), "[info]\nname=A\nauthor=B\n")
    // the ends of line of the file are kept
    assertEquals(set("[info]\r\nname=A\r\n", "info", "name", "B"), "[info]\r\nname=B\r\n")
  }

  test("a section in two parts: the game reads the last value, and so does the editor") {
    val text = "[info]\nname=A\n[map]\nx=1\n[info]\nname=B\n"
    assertEquals(value(text, "info", "name"), Some("B"))
    val changed = set(text, "info", "name", "C")
    assertEquals(changed, "[info]\nname=A\n[map]\nx=1\n[info]\nname=C\n")
    assertEquals(
      set(text, "info", "hint", "H"),
      "[info]\nname=A\nhint=H\n[map]\nx=1\n[info]\nname=B\n"
    )
  }

  test("the squares of the map and the starts of the players") {
    val text = setTile(setTile(Empty, 3, 2, 'X'), 14, 12, '_')
    assertEquals(row(text, 2), "B__X__________B")
    assertEquals(row(text, 12), "BBBBBBBBBBBBBB_")
    assertEquals(setTile(Empty, 15, 0, 'X'), Empty)
    assertEquals(setTile(Empty, 0, 13, 'X'), Empty)
    assertEquals(setTile(Empty, 1, 1, '?'), Empty)
    val moved = setStart(Empty, 1, 5, 6)
    assertEquals(LevelConfig.parse(moved).toOption.get.startPositions(1), (5, 6))
    assertEquals(setStart(Empty, 6, 5, 6), Empty)
    assertEquals(setStart(Empty, 0, 15, 6), Empty)
    // a row that is short or missing is filled with free squares
    val short = set(Empty, "map", "row03", "BX")
    assertEquals(row(short, 3), "BX_____________")
    assertEquals(row(setTile(short, 4, 3, 'B'), 3), "BX__B__________")
  }

  test("what is wrong with a level") {
    assertEquals(problems("x" * (MaxBytes + 1)), Vector("the file is too large for a level"))
    assertEquals(
      problems(Empty + "\u0000"),
      Vector("the file has characters that a level cannot have")
    )
    assertEquals(
      problems(Empty + "\u20ac"),
      Vector("the file has characters that a level cannot have")
    )
    assertEquals(problems(Empty + ";" + "x" * 300 + "\n"), Vector("a line is too long"))
    assertEquals(problems("hello"), Vector("section [info] is missing"))
    assertEquals(problems(set(Empty, "map", "row05", "B?")), Vector("[map] row05 is invalid"))
    // a start in a block is a start that the original has
    assertEquals(problems(setTile(setTile(Empty, 1, 1, 'B'), 13, 11, 'X')), Vector.empty)
    assertEquals(
      problems(set(Empty, "player", "pos2", "15 13")),
      Vector("player 2 starts outside the map")
    )
    // the game stops reading the starts at the first one that is wrong
    assertEquals(
      problems(set(Empty, "player", "pos4", "0 0")),
      Vector("the level is for 6 players, but has only 3 start positions")
    )
    assertEquals(
      problems(set(Empty, "bombs", "special", "snipe")),
      Vector("the special bomb cannot be a snipe bomb")
    )
    assertEquals(
      problems(set(Empty, "bombs", "default", "default")),
      Vector("the default bomb must be a kind of bomb")
    )
    assertEquals(
      problems(set(Empty, "bombs", "hidden", "row")),
      Vector("the hidden bomb cannot be a row or a column bomb: it has no owner")
    )
  }

  test("the number of players, and the look of another level") {
    def allowed(text: String) = LevelConfig.parse(text).toOption.get.playersAllowed
    assertEquals(allowed(Empty), 6)
    val four = setPlayers(Empty, 4)
    assertEquals(value(four, "info", "gameMode"), Some("R234--STDL"))
    assertEquals(allowed(four), 4)
    assertEquals(allowed(setPlayers(four, 1)), 2)
    assertEquals(allowed(setPlayers(four, 6)), 6)
    // the kinds of game of the level stay
    val teams = set(Empty, "info", "gameMode", "-23456-T--")
    assertEquals(value(setPlayers(teams, 3), "info", "gameMode"), Some("-23----T--"))
    assertEquals(problems(four), Vector.empty)
    val other = set(
      set(Empty, "graphics", "block02", "dark_block #000000 #111111 #222222"),
      "info",
      "name",
      "Other"
    )
    val looked = copySection(Empty, other, "graphics")
    assertEquals(value(looked, "graphics", "block02"), Some("dark_block #000000 #111111 #222222"))
    assertEquals(value(looked, "info", "name"), Some("New level"))
    assertEquals(looked.linesIterator.length, Empty.linesIterator.length)
    assertEquals(copySection(Empty, "hello", "graphics"), Empty)
    // the tabs between the name of a block and its colours stay a space between words
    val copied = copySection(set(Empty, "graphics", "block00", "x"), Empty, "graphics")
    assertEquals(value(copied, "graphics", "block00"), Some("karo_light  #000000 #FFD700 #FF8C00"))
    assertEquals(problems(copied), Vector.empty)
    assertEquals(
      LevelConfig.parse(copied).toOption.get.blocks,
      LevelConfig.parse(Empty).toOption.get.blocks
    )
  }

  test("the numbers of a level have limits") {
    assertEquals(
      problems(set(Empty, "player", "range", "100000")),
      Vector("[player] range must be between 0 and 255")
    )
    assertEquals(
      problems(set(set(Empty, "player", "bombs", "-1"), "map", "probBomb", "2000000000")),
      Vector(
        "[player] bombs must be between 0 and 255",
        "[map] probBomb must be between -200 and 200"
      )
    )
    assertEquals(
      problems(set(set(Empty, "player", "range", "200"), "player", "bombs", "100")),
      Vector.empty
    )
    // a number of the file that is not a number is what the game takes it for
    assertEquals(problems(set(Empty, "player", "specialBombs", "many")), Vector.empty)
    for (section, key, low, high) <- Numbers do
      assert(problems(set(Empty, section, key, (high + 1).toString)).nonEmpty, key)
      assert(problems(set(Empty, section, key, (low - 1).toString)).nonEmpty, key)
  }
