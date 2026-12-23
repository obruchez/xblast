package org.bruchez.olivier.xblast.sim

/** What follows a level: the message of the result and the jump of the winners. The oracle does not
  * play this part, so these tests only compare with what the source of the original says.
  */
class LevelEndSuite extends munit.FunSuite:

  /** Plays a reference game to its end. */
  private def played(ref: ReferenceReplay): Game =
    val level =
      LevelConfig.parse(ReferenceData.levels(ref.level)).fold(error => fail(error), identity)
    val setup = GameSetup(ref.teams, ref.lives, useRecLives = ref.recLives)
    val game = new Game(level, setup, ref.seed)
    val players = ref.teams.length
    for frame <- 0 until ref.actions.length / (2 * players) do
      game.step(Vector.tabulate(players) { p =>
        val at = 2 * (frame * players + p)
        Integer.parseInt(ref.actions.substring(at, at + 2), 16)
      })
    game

  test("the end of each reference game without bots: message, sound, winners who jump") {
    var winners = 0
    var others = 0
    for ref <- ReferenceData.replays if ref.botSeed.isEmpty do
      val game = played(ref)
      game.result()
      val team = game.storeResult()
      game.levelEnd(team)
      val sprites = game.display.playerSprites
      val winning = game.players.toVector.filter(_.team == team)
      if winning.nonEmpty then
        winners += 1
        assert(game.resultMessage.endsWith(" wins"), ref.name)
        assert(
          winning.exists(p => game.resultMessage == s"${GameSetup.DefaultNames(p.index)} wins")
        )
      else
        others += 1
        assert(Set("Draw Game", "Out of Time").contains(game.resultMessage), ref.name)
      // all the sounds stop, then the sound of the victory, in the middle
      assertEquals(
        game.display.sounds.toVector,
        Vector(SoundEvent(play = false, 0, 0), SoundEvent(play = true, Sound.Won, 7)),
        ref.name
      )
      // the message is in the status bar
      assert(game.display.textBoxes.exists(_.text == game.resultMessage), ref.name)
      // the winners jump: one picture of winnerAnime per frame, and round again
      for frame <- 0 until 10 do
        game.animateWinner()
        assertEquals(game.display.sounds.length, 0)
        for p <- winning do
          assertEquals(sprites(p.index).anime, Game.WinnerAnime(frame % 8), ref.name)
          assert(sprites(p.index).shown, ref.name)
      // everybody has their own colours again
      assertEquals(sprites.map(_.index), sprites.indices.toVector, ref.name)
      // then the same level again: before its first frame, the screen shows its map and the
      // players where they start
      val again = game.next(game.level, ref.seed)
      again.levelIntro()
      for p <- again.players do
        val sprite = again.display.playerSprites(p.index)
        assertEquals((sprite.x, sprite.y, sprite.anime), (p.x, p.y, Anime.StopDown), ref.name)
        assertEquals(sprite.shown, p.inActive == 0, ref.name)
      for y <- 0 until Geom.MazeH; x <- 0 until Geom.MazeW do
        assertEquals(again.display.square(x, y), again.map.block(x, y), s"${ref.name} $x $y")
    assert(winners > 0)
    assert(others > 0)
  }
