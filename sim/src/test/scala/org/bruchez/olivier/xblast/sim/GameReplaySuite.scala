package org.bruchez.olivier.xblast.sim

/** The reference games of the original, played again from the keys of the players. This runs on the
  * JVM and in JavaScript: both must give the same numbers as the original, bit for bit.
  */
class GameReplaySuite extends munit.FunSuite:

  private def level(name: String): LevelConfig =
    LevelConfig.parse(ReferenceData.levels(name)).fold(error => fail(error), identity)

  /** Plays the level of `ref` in `game` and compares it with the original. With `bots`, they must
    * choose the keys that the bots of the original chose.
    */
  private def play(game: Game, ref: ReferenceReplay, bots: Option[Bots] = None): Unit =
    val players = ref.teams.length
    val frames = ref.actions.length / (2 * players)
    var checks = 0L
    var frame = 0
    while frame < frames do
      val actions = Vector.tabulate(players) { p =>
        val at = 2 * (frame * players + p)
        Integer.parseInt(ref.actions.substring(at, at + 2), 16)
      }
      bots.foreach(b => assertEquals(b.actions(game, _ => true), actions, s"${ref.name} $frame"))
      game.step(actions)
      if game.gameTime % ReferenceData.checkEvery == 0 then
        // the state of the game, then what the screen shows
        checks = checks * 31 + game.state.hash
        checks = checks * 31 + game.display.scene.hash
      frame += 1
    assertEquals(checks, ref.checks, ref.name)
    assert(game.finished, ref.name)
    assertEquals(game.result(), ref.lastTeam, ref.name)
    assertEquals(game.state.hash, ref.endHash, ref.name)

  test("the reference games are there") {
    assertEquals(ReferenceData.replays.length, 36)
    assertEquals(ReferenceData.replays.count(_.botSeed.isDefined), 4)
    assertEquals(ReferenceData.series.count(_.head.botSeed.isDefined), 1)
    assertEquals(ReferenceData.series.map(_.length), Vector(4, 4, 4))
  }

  for ref <- ReferenceData.replays do
    test(s"${ref.name}: the same game as the original") {
      val game = new Game(level(ref.level), GameSetup(ref.teams, ref.lives), ref.seed)
      play(game, ref, ref.botSeed.map(new Bots(_)))
    }

  // games of several levels: the players keep their victories, some leave on the way, and a
  // level starts from what the level before left behind
  for levels <- ReferenceData.series do
    test(s"${levels.head.name}: the same ${levels.length} levels as the original") {
      var previous: Option[Game] = None
      // the same bots from the first level to the last one
      val bots = levels.head.botSeed.map(new Bots(_))
      for ref <- levels do
        val game = previous match
          case Some(before) =>
            ref.dropped.foreach(before.drop)
            before.next(level(ref.level), ref.seed)
          case None =>
            val setup = GameSetup(ref.teams, ref.lives, useRecLives = ref.recLives)
            new Game(level(ref.level), setup, ref.seed)
        play(game, ref, bots)
        game.storeResult()
        assertEquals(game.state.hash, ref.storedHash, ref.name)
        previous = Some(game)
    }
