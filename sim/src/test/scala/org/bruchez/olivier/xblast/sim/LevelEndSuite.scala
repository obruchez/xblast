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

  /** The reference games of four players without teams that somebody wins. */
  private def wonByOne: Vector[(Game, Int)] =
    for
      ref <- ReferenceData.replays
      if ref.botSeed.isEmpty && ref.teams == Vector(0, 0, 0, 0)
      game = played(ref)
      _ = game.result()
      team = game.storeResult()
      if team < 4
    yield (game, team)

  private def audience(game: Game): Vector[Sprite] =
    game.display.sprites.toVector
      .filter(s => s.kind == Sprite.Player && !game.display.playerSprites.exists(_ eq s))

  test("the score board after a level of four players") {
    val games = wonByOne
    assert(games.nonEmpty)
    for (game, team) <- games do
      val d = game.display
      val board = new ScoreBoard(4, numWins = 3, seed = 7)
      game.levelEnd(team)
      board.show(game, team)
      // the bombs of the level are gone: the players are the only sprites that stay
      val before = 4
      // three rows of steps for the audience, then one stand per player
      for x <- 0 until 15 do
        assertEquals((0 until 4).map(d.square(x, _)), Vector(7, 7, 7, 6))
        for i <- 0 until 4 do
          val up = if x < 3 then 0 else if x == 3 then 2 else if x < 9 then 4 else 6
          val down = if x < 3 then 1 else if x == 3 then 3 else if x < 9 then 5 else 6
          assertEquals((d.square(x, 4 + 2 * i), d.square(x, 5 + 2 * i)), (up, down), s"$x $i")
        assertEquals(d.square(x, 12), 6)
      // the players on their stands: the winner is happy, the others are not
      for p <- game.players do
        val sprite = d.playerSprites(p.index)
        assertEquals((sprite.x, sprite.y), (256, (3 + 2 * p.index) * 48 + 24))
        assert(sprite.shown)
        assertEquals(sprite.anime, if p.team == team then Anime.Winner else Anime.Looser)
      // one bomb for the only victory, next to the winner
      val bombs = d.sprites.toVector.filter(_.kind == Sprite.Bomb)
      assertEquals(bombs.map(b => (b.x, b.y)), Vector((384, (4 + 2 * team) * 48 + 24)))
      // the names
      val names = d.sprites.toVector.filter(_.kind == Sprite.Text)
      assertEquals(names.map(_.text).toSet, GameSetup.DefaultNames.take(4).toSet)
      for s <- names do
        val i = GameSetup.DefaultNames.indexOf(s.text)
        assertEquals((s.x, s.y, s.w, s.h, s.anime), (16, (5 + 2 * i) * 48 + 9, 160, 30, 13))
      // 15, 16 and 15 spectators; those who look like a player of the game are for this player
      val crowd = audience(game)
      assertEquals(crowd.length, 46)
      assert(crowd.forall(s => s.shown && s.index >= 0 && s.index < 6))
      assert(crowd.forall(s => s.x >= -36 && s.x < 960 && s.y > -70 && s.y <= 32))
      assertEquals(crowd.map(_.index).toSet, (0 until 6).toSet)
      assert(d.textBoxes.exists(_.text == "Scoreboard"))
      assertEquals(d.sounds.toVector, Vector(SoundEvent(play = true, Sound.Appl, 7)))
      // the audience moves: 40 frames later, a spectator who is for nobody is where it started
      val others = crowd.filter(_.index >= 4)
      val start = others.map(_.anime)
      board.animate()
      assertEquals(d.sounds.length, 0)
      for _ <- 0 until 40 do board.animate()
      assertEquals(others.map(_.anime), start)
      for s <- crowd if s.index < 4 do
        val happy = ScoreBoard.Winner.contains(s.anime)
        val sad = ScoreBoard.Looser.contains(s.anime)
        assert(if game.players(s.index).team == team then happy else sad)
      // the sprites are still sorted for the painter
      val keys = d.sprites.map(s => s.y + s.ysort)
      assertEquals(keys.toVector, keys.toVector.sorted)
      board.hide()
      assertEquals(d.sprites.length, before)
      assert(!game.gameOver(3))
      assert(game.gameOver(1))
  }

  test("the winner of a game of four players") {
    for (game, team) <- wonByOne do
      val d = game.display
      val before = 4
      val board = new ScoreBoard(4, numWins = 1, seed = 11)
      game.levelEnd(team)
      board.show(game, team)
      board.showWinner(game, team)
      // the audience is one row lower, over a drop; the large stand is in the middle
      for x <- 0 until 15 do
        assertEquals((0 until 5).map(d.square(x, _)), Vector(1, 7, 7, 7, 8))
        val stand = x >= 6 && x <= 8
        assertEquals(
          (6 to 8).map(d.square(x, _)),
          if stand then Vector(0, 0, 1) else Vector(6, 6, 6)
        )
        val small = x == 3 || x == 7 || x == 11
        assertEquals((d.square(x, 10), d.square(x, 11)), if small then (4, 5) else (6, 6))
      val winner = game.players.find(_.team == team).get
      val big = d.playerSprites(winner.index)
      assertEquals((big.x, big.y, big.anime), (448, 228, Anime.BigWinner))
      val others = game.players.toVector.filter(_.team != team).map(p => d.playerSprites(p.index))
      assertEquals(others.map(s => (s.x, s.y)), Vector((192, 456), (448, 456), (704, 456)))
      assert(others.forall(_.anime == Anime.DamagedDown))
      val texts = d.sprites.toVector.filter(_.kind == Sprite.Text)
      assertEquals(
        texts.map(s => (s.text, s.x, s.y, s.w, s.h)),
        Vector((GameSetup.DefaultNames(winner.index), 432, 392, 96, 32))
      )
      assertEquals(d.sprites.count(_.kind == Sprite.Bomb), 0)
      assertEquals(audience(game).length, 46)
      assert(audience(game).forall(s => s.y > -22 && s.y <= 80))
      assert(d.textBoxes.exists(_.text == "CONGRATULATIONS!"))
      assertEquals(d.sounds.toVector, Vector(SoundEvent(play = true, Sound.Finale, 7)))
      // the wave: everybody does the same thing, but not at the same time
      val crowd = audience(game)
      for _ <- 0 until 3 do board.animate()
      assert(crowd.map(_.anime).toSet.size > 1)
      board.hide()
      assertEquals(d.sprites.length, before)
      assertEquals(d.sounds.toVector, Vector(SoundEvent(play = false, Sound.Finale, 0)))
  }
