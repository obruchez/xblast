package org.bruchez.olivier.xblast.server

import java.io.{ByteArrayOutputStream, PrintStream}
import java.nio.file.{Files, Paths}

class AdminSuite extends munit.FunSuite:

  private def run(input: String, args: String*): (Int, String) =
    val bytes = new ByteArrayOutputStream
    val code = Admin.run(args, () => input, new PrintStream(bytes, true, "UTF-8"))
    (code, bytes.toString("UTF-8").trim)

  private def database(): String =
    val file = Files.createTempDirectory("xblast-admin").resolve("accounts.db").toString
    val store = new AccountStore(file, () => 1798000000L, cost = Passwords.Cost(64, 1))
    try
      val ann = store.register("Ann", "correct horse").toOption.get
      val bob = store.register("Bob", "battery staple").toOption.get
      store.record(Vector(ann.id -> 2, bob.id -> 1), Some("ABCDEFGH23"), 3)
    finally store.close()
    file

  test("the accounts and the games of a player are listed") {
    val file = database()
    val (code, list) = run("", file, "list")
    assertEquals(code, 0)
    val lines = list.linesIterator.toVector
    assertEquals(lines.length, 3)
    assert(lines(0).contains("Ann") && lines(0).contains("(not official)"), lines(0))
    // 2 levels of 3: 1333 points for this game, and 1032 as the new ranking
    assert(lines(0).trim.startsWith("1032"), lines(0))
    assert(lines(1).contains("Bob"))
    assertEquals(lines(2), "2 accounts")
    val (_, games) = run("", file, "games", "ann")
    assert(games.contains("2 levels") && games.contains("ABCDEFGH23"), games)
    assert(games.contains("2026-12-2"), games)
    assert(games.endsWith("1 games"))
    assertEquals(run("", file, "games", "Nobody"), (0, "0 games"))
  }

  test("a new password, read from the input") {
    val file = database()
    assertEquals(run("another horse", file, "password", "ann"), (0, "ann has a new password"))
    assertEquals(
      run("short", file, "password", "Ann"),
      (1, "the password must have 8 to 64 characters")
    )
    assertEquals(run("another horse", file, "password", "Cid"), (1, "there is no account Cid"))
    val store = new AccountStore(file, () => 0)
    try
      assert(store.login("Ann", "another horse").isRight)
      assert(store.login("Ann", "correct horse").isLeft)
    finally store.close()
  }

  test("an account is deleted, and the database is copied") {
    val file = database()
    val copy = file + ".copy"
    assertEquals(run("", file, "backup", copy), (0, s"the copy is in $copy"))
    assertEquals(run("", file, "backup", copy), (1, s"$copy is there already"))
    assertEquals(run("", file, "delete", "Bob"), (0, "the account Bob is gone"))
    assertEquals(run("", file, "delete", "Bob"), (1, "there is no account Bob"))
    assert(run("", file, "list")._2.endsWith("1 accounts"))
    assert(run("", copy, "list")._2.endsWith("2 accounts"))
  }

  test("what is not a command") {
    assertEquals(run("", "list"), (2, Admin.Usage))
    assertEquals(run(""), (2, Admin.Usage))
    val file = database()
    assertEquals(run("", file), (2, Admin.Usage))
    assertEquals(run("", file, "games"), (2, Admin.Usage))
    assertEquals(run("", file, "erase", "everything"), (2, Admin.Usage))
    // a file that is not there is not made
    val missing = file + ".missing"
    assertEquals(run("", missing, "list"), (1, s"there is no database file $missing"))
    assert(!Files.exists(Paths.get(missing)))
  }
