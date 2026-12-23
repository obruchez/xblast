package org.bruchez.olivier.xblast.sim

/** The start of 16 levels, compared with the original. This runs on the JVM and in JavaScript: both
  * must give the same numbers, bit for bit.
  */
class LevelStartSuite extends munit.FunSuite:

  test("the reference data are there") {
    // 16 levels for the single games, 12 more for the games of several levels
    assertEquals(ReferenceData.levels.size, 28)
    assertEquals(ReferenceData.games.length, 64)
  }

  for ref <- ReferenceData.games do
    test(s"${ref.level}.${ref.game}: level configuration and state before the first frame") {
      val level = LevelConfig
        .parse(ReferenceData.levels(ref.level))
        .fold(error => fail(error), identity)
      assertEquals(StateBuffer.hex(StateBuffer.hash(level.dump)), ref.configHash)
      val game = new Game(level, GameSetup(ref.teams, ref.lives), ref.seed)
      assertEquals(StateBuffer.hex(game.state.hash), ref.startHash)
    }
