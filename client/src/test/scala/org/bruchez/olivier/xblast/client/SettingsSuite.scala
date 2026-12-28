package org.bruchez.olivier.xblast.client

import org.bruchez.olivier.xblast.media.PlayerLook

class SettingsSuite extends munit.FunSuite:

  test("the default settings are clean, and come back from their text") {
    val s = Settings()
    assertEquals(s.clean, s)
    assertEquals(Settings.read(s.write), s)
    assertEquals(s.players, 4)
    assertEquals(s.bindings("arrowup"), "up")
    assertEquals(s.bindings("space"), "bomb")
    assertEquals(s.bindings("c"), "stop")
    assertEquals(s.bindings.size, 16)
    assert(!s.walkOn)
    assertEquals(Settings.ActionNames.toSet, Settings.DefaultKeys.keySet)
  }

  test("changed settings come back from their text") {
    val s = Settings("Olivier", "punk", bots = 5, lives = 1, wins = 9)
      .bind("bomb", "m")
      .bind("up", "i")
    assertEquals(Settings.read(s.write), s)
    assertEquals(s.keys("bomb"), Vector("m"))
    assertEquals(s.keys("up"), Vector("i"))
    assertEquals(s.players, 6)
  }

  test("walking until the stop key comes back from the text, and old texts have no stop key") {
    val s = Settings(walkOn = true)
    assert(s.write.contains("walk=key"))
    assert(Settings.read(s.write).walkOn)
    // a text of before: no line for the way to stop, none for the stop key, and "c" taken
    val old = Settings()
      .bind("pause", "c")
      .write
      .linesIterator
      .filterNot(l => l.startsWith("walk=") || l.startsWith("key.stop="))
      .mkString("\n")
    val read = Settings.read(old)
    assert(!read.walkOn)
    assertEquals(read.keys("pause"), Vector("c"))
    assertEquals(read.keys("stop"), Vector("e"))
  }

  test("a key serves one action: the other action loses it") {
    val s = Settings().bind("special", "space")
    assertEquals(s.keys("special"), Vector("space"))
    assertEquals(s.keys("bomb"), Vector("enter"))
    assertEquals(s.bindings("space"), "special")
    // the last key of an action can go: the action then has no key
    val t = s.bind("pause", "enter")
    assertEquals(t.keys("bomb"), Vector.empty)
    assertEquals(Settings.read(t.write), t)
    // not an action, or the key that cancels: nothing changes
    assertEquals(s.bind("fly", "f"), s)
    assertEquals(s.bind("bomb", "escape"), s)
  }

  test("a text from somewhere else: what is wrong becomes the default") {
    assertEquals(Settings.read(""), Settings())
    assertEquals(
      Settings.read("nonsense\n=3\nbots=many\nlives=0\nwins=10\nshape=dragon"),
      Settings()
    )
    val s = Settings.read(
      "name=  A very long name indeed \nbots=1\nkey.up=W  w \tk\nkey.left=w a\nkey.fly=f"
    )
    assertEquals(s.name, "A very lon")
    assertEquals(s.bots, 1)
    assertEquals(s.keys("up"), Vector("w", "k"))
    assertEquals(s.keys("left"), Vector("a"))
    // "left" asked for W too late; the actions that the text does not name keep their keys
    assertEquals(s.keys("down"), Vector("arrowdown", "s"))
    assert(!s.keys.contains("fly"))
    assertEquals(Settings.read("name=\u0007\u0001").name, "You")
    assertEquals(Settings.read("name=a=b").name, "a=b")
  }

  test("the page says where each key works: every action, once") {
    assertEquals(Settings.Where.flatMap(_._2).sorted, Settings.ActionNames.sorted)
  }

  test("the names of the keys") {
    assertEquals(Settings.key(" "), "space")
    assertEquals(Settings.key("ArrowUp"), "arrowup")
    assertEquals(Settings.key("W"), "w")
    assertEquals(Settings.label("space"), "Space")
    assertEquals(Settings.label("w"), "W")
    assertEquals(Settings.label("arrowleft"), "\u2190")
    assertEquals(Settings.label("enter"), "Enter")
  }

  test("the shapes: 20, and the default one first") {
    assertEquals(PlayerLook.Shapes.length, 20)
    assertEquals(PlayerLook.Shapes.distinct.length, 20)
    assertEquals(PlayerLook.Shapes.head, "normal")
  }

  test("the names for the guests: all of them can be used, and none is taken by a bot") {
    import org.bruchez.olivier.xblast.protocol.Protocol
    import org.bruchez.olivier.xblast.sim.GameSetup
    val all = Nicknames.all
    assertEquals(all.length, 1600)
    assertEquals(all.distinct.length, all.length)
    assert(all.forall(Protocol.validName), all.filterNot(Protocol.validName).take(3))
    assert(!all.contains(Settings.DefaultName))
    assert(all.forall(name => !GameSetup.DefaultNames.contains(name)))
    assertEquals(Nicknames.pick(_ => 0), "Brave Otter")
    assertEquals(Nicknames.pick(n => n - 1), "Cosmic Marmot")
  }

  test("the line about the server for a visitor who is not connected") {
    def line(players: Int, rooms: Int, waiting: Int): Option[String] =
      Online.nowLine(s"""{"players":$players,"rooms":$rooms,"waiting":$waiting}""")
    assertEquals(line(0, 0, 0), Some("Nobody is on the server now."))
    assertEquals(line(1, 0, 0), Some("Now on the server: 1 player, no room."))
    assertEquals(line(5, 2, 1), Some("Now on the server: 5 players, 2 rooms (1 waiting for players)."))
    assertEquals(line(2, 1, 0), Some("Now on the server: 2 players, 1 room (0 waiting for players)."))
    assertEquals(Online.nowLine("<html>"), None)
    assertEquals(Online.nowLine(""), None)
  }
