package org.bruchez.olivier.xblast.sim

/** The 32 reference games of the original, played again from the keys of the players. This runs on
  * the JVM and in JavaScript: both must give the same numbers as the original, bit for bit.
  */
class GameReplaySuite extends munit.FunSuite:

  test("the reference games are there") {
    assertEquals(ReferenceData.replays.length, 32)
  }

  for ref <- ReferenceData.replays do
    test(s"${ref.name}: the same game as the original") {
      val level = LevelConfig
        .parse(ReferenceData.levels(ref.level))
        .fold(error => fail(error), identity)
      val game = new Game(level, GameSetup(ref.teams, ref.lives), ref.seed)
      val players = ref.teams.length
      val frames = ref.actions.length / (2 * players)
      var checks = 0L
      var frame = 0
      while frame < frames do
        val actions = Vector.tabulate(players) { p =>
          val at = 2 * (frame * players + p)
          Integer.parseInt(ref.actions.substring(at, at + 2), 16)
        }
        game.step(actions)
        if game.gameTime % ReferenceData.checkEvery == 0 then checks = checks * 31 + game.state.hash
        frame += 1
      assertEquals(checks, ref.checks)
      assert(game.finished)
      assertEquals(game.result(), ref.lastTeam)
      assertEquals(game.state.hash, ref.endHash)
    }
