package org.bruchez.olivier.xblast.server

import java.nio.file.{Files, Paths}

import org.bruchez.olivier.xblast.protocol.{PlayedGame, RankChange}

class AccountStoreSuite extends munit.FunSuite:

  private val cheap = Passwords.Cost(64, 1)
  private val wrong = Left("wrong name or password")
  private val wait = Left("too many wrong passwords: wait a minute")

  private final class Fixture:
    var time = 1000000L
    val file: String = Files.createTempDirectory("xblast-accounts").resolve("accounts.db").toString
    def open(): AccountStore = new AccountStore(file, () => time, cost = cheap)

  private def withStore(body: (AccountStore, Fixture) => Unit): Unit =
    val fixture = new Fixture
    val store = fixture.open()
    try body(store, fixture)
    finally store.close()

  private def make(store: AccountStore, names: String*): Vector[Long] =
    names.toVector.map(name => store.register(name, "correct horse").toOption.get.id)

  test("an account is made, and its password opens it") {
    withStore { (store, _) =>
      val Right(ann) = store.register("Ann", "correct horse"): @unchecked
      assertEquals(ann.name, "Ann")
      assertEquals(ann.record, Atp.New)
      assertEquals(store.login("Ann", "correct horse"), Right(ann))
      // the case of the letters of the name does not count; the name is shown as it was made
      assertEquals(store.login("ANN", "correct horse"), Right(ann))
      assertEquals(store.login("Ann", "correct horsf"), wrong)
      assertEquals(store.login("Bob", "correct horse"), wrong)
      assertEquals(store.login("", ""), wrong)
      assertEquals(store.login("Ann", "x" * 100000), wrong)
      assertEquals(store.names, Set("ann"))
      assertEquals(store.count, 1)
    }
  }

  test("what cannot be an account") {
    withStore { (store, _) =>
      val short = Left("the password must have 8 to 64 characters")
      val unusable = Left("this name cannot be used")
      assert(store.register("Ann", "correct horse").isRight)
      assertEquals(store.register("ann", "another horse"), Left("this name is taken"))
      assertEquals(store.register("Ann", "x"), short)
      assertEquals(store.register("Bob", "1234567"), short)
      assertEquals(store.register("Bob", "x" * 65), short)
      assertEquals(store.register("<b>", "correct horse"), unusable)
      assertEquals(store.register("", "correct horse"), unusable)
      assertEquals(store.register("x" * 17, "correct horse"), unusable)
      assertEquals(store.register("olli", "correct horse"), Left("this name is the name of a bot"))
      // a name that looks like a piece of a statement is only a name that cannot be used
      assertEquals(store.register("a'; DROP TABLE account; --", "correct horse"), unusable)
      assertEquals(store.login("' OR '1'='1", "' OR '1'='1"), wrong)
      // and a password is never a piece of a statement
      assert(store.register("Bob", "'); DROP TABLE account; --").isRight)
      assert(store.login("Bob", "'); DROP TABLE account; --").isRight)
      assertEquals(store.count, 2)
    }
  }

  test("the accounts are in the file: they are there again after a restart") {
    val fixture = new Fixture
    val first = fixture.open()
    val ann = first.register("Ann", "correct horse").toOption.get
    val bob = first.register("Bob", "battery staple").toOption.get
    assertEquals(first.record(Vector(ann.id -> 3, bob.id -> 1), Some("ABCDEFGH23"), 5).length, 2)
    first.close()
    val second = fixture.open()
    try
      val again = second.login("Ann", "correct horse").toOption.get
      assertEquals(again.id, ann.id)
      assertEquals(again.record.games, 1)
      assertEquals(again.record.scores.last, 1500 * Atp.Point)
      assertEquals(second.games("Ann", 10).map(_.replay), Vector(Some("ABCDEFGH23")))
      // the passwords are not in the file as they are
      val bytes = new String(Files.readAllBytes(Paths.get(fixture.file)), "ISO-8859-1")
      assert(!bytes.contains("correct horse") && !bytes.contains("battery staple"))
      assert(bytes.contains("argon2id$"))
    finally second.close()
  }

  test("a game gives the points out again, and goes into the history of its players") {
    withStore { (store, fixture) =>
      val ids = make(store, "Toto", "Titi", "Tata")
      // the example of The XBlast Center
      assertEquals(
        store.record(ids.zip(Vector(5, 3, 4)), None, 12),
        Vector(
          RankChange("Toto", 1000, 1024),
          RankChange("Titi", 1000, 976),
          RankChange("Tata", 1000, 1000)
        )
      )
      fixture.time += 60
      // the points in play are now the rankings: 1024.375 + 975.625
      val second = store.record(Vector(ids(1) -> 2, ids(0) -> 0), Some("ABCDEFGH23"), 2)
      assertEquals(second.map(_.name), Vector("Titi", "Toto"))
      assertEquals(second(0).before, 976)
      val titi = store.login("Titi", "correct horse").toOption.get
      assertEquals(titi.record.games, 2)
      assertEquals(titi.record.scores.takeRight(2), Vector(750 * Atp.Point, 2000 * Atp.Point))
      assertEquals(
        store.games("Titi", 10),
        Vector(
          PlayedGame(1000060, Some("ABCDEFGH23"), 2, 2000, titi.record.points),
          PlayedGame(1000000, None, 3, 750, 976)
        )
      )
      assertEquals(store.games("Titi", 1).length, 1)
      assertEquals(store.games("Nobody", 10), Vector.empty)
      // a game that does not count changes nothing: no level won, one player, no such account
      assertEquals(store.record(Vector(ids(0) -> 0, ids(1) -> 0), None, 3), Vector.empty)
      assertEquals(store.record(Vector(ids(0) -> 2), None, 3), Vector.empty)
      assertEquals(store.record(Vector(ids(0) -> 2, 999L -> 1), None, 3), Vector.empty)
      assertEquals(store.games("Toto", 10).length, 2)
      intercept[IllegalArgumentException](store.record(Vector(ids(0) -> 2, ids(0) -> 1), None, 3))
    }
  }

  test("the ranking list: the official rankings first, the best first") {
    withStore { (store, _) =>
      val ids = make(store, "Ann", "Bob", "Cid", "Dan")
      // Ann and Bob play 10 games: official (Bob wins 7 of them); Cid and Dan play one
      for game <- 0 until 10 do
        val ann = if game < 7 then 0 else 2
        store.record(Vector(ids(0) -> ann, ids(1) -> (2 - ann)), None, 2)
      store.record(Vector(ids(2) -> 3, ids(3) -> 0), None, 3)
      val list = store.standings(10)
      assertEquals(list.map(_.name), Vector("Bob", "Ann", "Cid", "Dan"))
      assertEquals(list.map(_.official), Vector(true, true, false, false))
      assertEquals(list.map(_.games), Vector(10, 10, 1, 1))
      assert(list(0).points > list(1).points && list(2).points > list(3).points)
      assertEquals(store.standings(2).map(_.name), Vector("Bob", "Ann"))
    }
  }

  test("after 5 wrong passwords, an account waits for a minute") {
    withStore { (store, fixture) =>
      store.register("Ann", "correct horse")
      for _ <- 0 until 5 do assertEquals(store.login("Ann", "wrong horse"), wrong)
      // even the right password must wait
      assertEquals(store.login("Ann", "correct horse"), wait)
      assertEquals(store.login("ann", "correct horse"), wait)
      // a name without an account has no such count
      for _ <- 0 until 8 do assertEquals(store.login("Bob", "wrong horse"), wrong)
      fixture.time += 61
      assert(store.login("Ann", "correct horse").isRight)
      // the right password forgets the wrong ones
      for _ <- 0 until 4 do store.login("Ann", "wrong horse")
      assert(store.login("Ann", "correct horse").isRight)
      for _ <- 0 until 4 do store.login("Ann", "wrong horse")
      assert(store.login("Ann", "correct horse").isRight)
    }
  }

  test("the administrator gives a new password, deletes an account, and makes a copy") {
    withStore { (store, fixture) =>
      val ann = store.register("Ann", "correct horse").toOption.get
      val bob = store.register("Bob", "battery staple").toOption.get
      store.record(Vector(ann.id -> 1, bob.id -> 2), None, 3)
      assert(store.setPassword("ann", "another horse"))
      assert(!store.setPassword("Nobody", "another horse"))
      assertEquals(store.login("Ann", "correct horse"), wrong)
      assert(store.login("Ann", "another horse").isRight)
      intercept[IllegalArgumentException](store.setPassword("Ann", "short"))
      val copy = fixture.file + ".copy"
      store.backup(copy)
      assert(store.delete("Bob"))
      assert(!store.delete("Bob"))
      assertEquals(store.names, Set("ann"))
      assertEquals(store.login("Bob", "battery staple"), wrong)
      // the game stays in the history of the other player
      assertEquals(store.games("Ann", 10).length, 1)
      // the name is free again, with a new record
      assertEquals(store.register("Bob", "battery staple").map(_.record), Right(Atp.New))
      // the copy is a whole database, as it was
      val old = new AccountStore(copy, () => 0, cost = cheap)
      try
        assertEquals(old.names, Set("ann", "bob"))
        assertEquals(old.games("Bob", 10).length, 1)
        assert(old.login("Ann", "another horse").isRight)
      finally old.close()
    }
  }
