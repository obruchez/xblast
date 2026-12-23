package org.bruchez.olivier.xblast.server

import scala.util.Random

class AtpSuite extends munit.FunSuite:

  import Atp.*

  test("the example of The XBlast Center: three new players, 5, 3 and 4 levels") {
    val Some(scores) = Atp.scores(Vector(Start, Start, Start), Vector(5, 3, 4)): @unchecked
    assertEquals(scores, Vector(1250 * Point, 750 * Point, 1000 * Point))
    val Some(after) = settle(Vector(New, New, New), Vector(5, 3, 4)): @unchecked
    // "1# TOTO 1024, 2# TATA 1000, 3# TITI 976"
    assertEquals(after.map(_.points), Vector(1024, 976, 1000))
    assertEquals(after.map(_.ranking), Vector(1024375, 975625, 1000000))
    assertEquals(after.map(_.games), Vector(1, 1, 1))
    assertEquals(after(0).scores, Vector.fill(19)(Start) :+ 1250 * Point)
  }

  test("a new player has 1000 points, and is official after 10 games") {
    assertEquals(New.points, 1000)
    assertEquals(New.ranking, Start)
    assert(!New.official)
    var record = New
    for _ <- 1 to 10 do
      assertEquals(record.official, false)
      record = record.add(Start)
    assert(record.official)
    assertEquals(record.points, 1000)
  }

  test("the latest score counts most, and a score is forgotten after 20 games") {
    // the weights: 39/20 for the latest score, 1/20 for the oldest
    assertEquals(New.add(2000 * Point).ranking, (361 * 1000 + 39 * 2000) * Point / 400)
    assertEquals(New.add(2000 * Point).add(Start).ranking, (363 * 1000 + 37 * 2000) * Point / 400)
    var record = New.add(2000 * Point)
    for _ <- 1 to 19 do record = record.add(Start)
    assertEquals(record.ranking, (399 * 1000 + 2000) * Point / 400)
    assertEquals(record.add(Start).ranking, Start)
    assertEquals(record.add(Start).games, 21)
  }

  test("a game without a level won, or with one player, does not count") {
    assertEquals(Atp.scores(Vector(Start, Start), Vector(0, 0)), None)
    assertEquals(Atp.scores(Vector(Start), Vector(3)), None)
    assertEquals(Atp.scores(Vector.empty, Vector.empty), None)
    assertEquals(settle(Vector(New, New), Vector(0, 0)), None)
  }

  test("no point is lost or made, whatever the game") {
    val random = new Random(4)
    for _ <- 0 until 2000 do
      val players = 2 + random.nextInt(5)
      val stakes = Vector.fill(players)(random.nextInt(5000 * Point))
      val wins = Vector.fill(players)(random.nextInt(10))
      Atp.scores(stakes, wins) match
        case None         => assertEquals(wins.sum, 0)
        case Some(scores) =>
          assertEquals(scores.map(_.toLong).sum, stakes.map(_.toLong).sum)
          val pool = stakes.map(_.toLong).sum
          for i <- 0 until players do
            // the exact share, to less than one thousandth of a point
            val exact = pool * wins(i) / wins.sum
            assert(scores(i) == exact || scores(i) == exact + 1, (stakes, wins, scores))
            // who won more levels does not get less
            for j <- 0 until players if wins(i) > wins(j) do assert(scores(i) >= scores(j))
            for j <- 0 until players if wins(i) == wins(j) do
              assert(math.abs(scores(i) - scores(j)) <= 1)
  }

  test("the one who wins everything takes all the points, and a score has a limit") {
    assertEquals(
      Atp.scores(Vector(1200 * Point, 900 * Point), Vector(3, 0)),
      Some(Vector(2100 * Point, 0))
    )
    assertEquals(New.add(Int.MaxValue).scores.last, MaxScore)
    intercept[IllegalArgumentException](Record(Vector.fill(19)(Start), 0))
    intercept[IllegalArgumentException](Record(Vector.fill(20)(-1), 0))
    intercept[IllegalArgumentException](Atp.scores(Vector(1, 2), Vector(1)))
    intercept[IllegalArgumentException](Atp.scores(Vector(1, 2), Vector(1, -1)))
  }
