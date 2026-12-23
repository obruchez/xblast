package org.bruchez.olivier.xblast.sim

import Geom.*

/** What the players see between two levels and at the end of their game (intro.c): the score board,
  * then the winner of the game, both with an audience.
  *
  * One score board serves for a whole game of several levels. The oracle does not play this part of
  * the original, so it is written from the source and not checked against a run.
  *
  * @param numPlayers
  *   the players of the game
  * @param numWins
  *   the victories that win the game
  * @param seed
  *   for the audience. The original draws it with the random numbers that the game does not use
  */
final class ScoreBoard(numPlayers: Int, numWins: Int, seed: Int):

  import ScoreBoard.*

  private val rng = Rng.seeded(seed)

  // mapScoreBoard: the tiles, by column
  private val tiles = Array.fill(MazeW, MazeH)(Floor)
  private val scoreX = new Array[Int](MaxPlayer)
  private val scoreY = new Array[Int](MaxPlayer)
  private val nameX = new Array[Int](MaxPlayer)
  private val nameY = new Array[Int](MaxPlayer)

  private final class Spectator(val x: Int, val y: Int, val team: Int):
    var data: Vector[Int] = Vector.empty
    var phase = 0
    var sprite: Sprite | Null = null

  private var audience = Vector.empty[Spectator]

  // what is on the screen now, to take it away
  private var display: Display | Null = null
  private var extras = Vector.empty[Sprite]
  private var finale = false

  /** One spectator per square of the rows of the audience, a bit off its place. */
  private def seat(rows: Range, shifted: Int): Unit =
    val seats = Vector.newBuilder[Spectator]
    for y <- rows do
      var x = if y == shifted then -BlockWidth / 2 else 0
      while x < PixW do
        val sx = x + rng.number(BaseX) - BaseX / 2
        val sy = y - rng.number(BaseY) - 4 * BlockHeight / 3
        seats += new Spectator(sx, sy, rng.number(math.max(DefaultPlayers, numPlayers)))
        x += BlockWidth
    audience = seats.result()

  // InitScoreBoard
  locally {
    val (yStart, yStep, yAudience) = numPlayers match
      case 2 => (5, 4, 3)
      case 3 => (4, 3, 3)
      case 4 => (4, 2, 3)
      case 5 => (3, 2, 3)
      case _ => (1, 2, 1)
    for x <- 0 until MazeW; y <- 0 until MazeH do
      tiles(x)(y) = if y < yAudience then Step else Floor
    // one stand per player: the high part, the steps, then the low part with the trophies
    for i <- 0 until numPlayers do
      val y = yStart + yStep * i
      for x <- 0 until 3 do
        tiles(x)(y) = RightUp
        tiles(x)(y + 1) = RightDown
      tiles(3)(y) = MidUp
      tiles(3)(y + 1) = MidDown
      for x <- 4 until math.min(MazeW, 6 + numWins) do
        tiles(x)(y) = LeftUp
        tiles(x)(y + 1) = LeftDown
      scoreX(i) = BlockWidth * 4
      scoreY(i) = (y - 1) * BlockHeight + 4 * BaseY
      nameX(i) = BlockWidth / 4
      nameY(i) = (y + 1) * BlockHeight + 3 * BaseY / 2
    seat(0 until BlockHeight * yAudience by BlockHeight, BlockHeight)
  }

  private def showPlayer(d: Display, ps: Player, x: Int, y: Int, anime: Int): Unit =
    ps.x = x
    ps.y = y
    val sprite = d.playerSprites(ps.index)
    d.move(sprite, x, y)
    sprite.mode = Sprite.Mapped
    sprite.anime = anime

  private def start(game: Game): Display =
    hide()
    game.finish()
    val d = game.display
    display = d
    d.clearSounds()
    d.drawBlocks((x, y) => tiles(x)(y))
    d

  /** ShowScoreBoard: after a level, with the team that won it (the result of `storeResult`). */
  def show(game: Game, lastTeam: Int): Unit =
    val d = start(game)
    val players = game.players
    val maxNumWins = game.maxNumWins
    d.resetStatusBar(players, "Scoreboard")
    val sprites = Vector.newBuilder[Sprite]
    for i <- 0 until numPlayers do
      val ps = players(i)
      val anime =
        if ps.inActive != 0 then Anime.StopUp
        else if ps.team == lastTeam then Anime.Winner
        else if ps.victories == maxNumWins then Anime.StopDown
        else Anime.Looser
      showPlayer(d, ps, scoreX(i), scoreY(i), anime)
      // one bomb per victory
      for j <- 0 until ps.victories do
        sprites += d.createBomb(mini = false, (6 + j) * BlockWidth, ps.y + BlockHeight, 0)
      sprites += d.createText(d.names(i), nameX(i), nameY(i), NameWidth, NameHeight, NameStyle)
    extras = sprites.result()
    var winners = 0
    for i <- 0 until numPlayers do if players(i).team == lastTeam then winners |= 1 << i
    // ShowAudience: a spectator who looks like a player of the game is for this player
    for s <- audience do
      s.data =
        if s.team < numPlayers then if (winners & (1 << s.team)) != 0 then Winner else Looser
        // the original compares the winners with the number 6 here, so the others are sad only
        // when the second and the third player win together
        else if winners == MaxPlayer then OtherLooser
        else OtherWinner
      s.phase = rng.number(s.data.length)
      s.sprite = d.createPlayer(s.team, s.x, s.y, s.data(s.phase))
    d.play(Sound.Appl, Sound.MiddlePosition)

  /** InitWinner and ShowWinner: at the end of the game, with the team that won the last level. */
  def showWinner(game: Game, lastTeam: Int): Unit =
    // the score board goes away first, with its audience
    hide()
    // InitWinner
    for x <- 0 until MazeW; y <- 0 until MazeH do
      tiles(x)(y) =
        if y == 0 then RightDown
        else if y <= 3 then Step
        else if y == 4 then Drop
        else Floor
    seat(BlockHeight to BlockHeight * 3 by BlockHeight, 2 * BlockHeight)
    // ShowWinner
    val players = game.players
    val size = new Array[Int](MaxPlayer + 1)
    val placed = new Array[Int](MaxPlayer + 1)
    val teamStart = new Array[Int](MaxPlayer + 1)
    def team(ps: Player): Int = if ps.team >= 0 && ps.team < MaxPlayer then ps.team else MaxPlayer
    for i <- 0 until numPlayers do size(team(players(i))) += 1
    val n = if lastTeam >= 0 && lastTeam < MaxPlayer then size(lastTeam) else 0
    val gap = if numPlayers - n >= 5 then 2 else 3
    var s = 0
    for t <- 0 until MaxPlayer if t != lastTeam do
      teamStart(t) = s
      if size(t) > 0 then s += 2 * size(t) - 1 + gap
    s = (s - 3) / 2
    val (xStart, xStep) = n match
      case 1 => (7, 2)
      case 2 => (6, 2)
      case 3 => (5, 2)
      case 4 => (4, 2)
      case 5 => (3, 2)
      case _ => (3, 1)
    def put(x: Int, y: Int, tile: Int): Unit = if x >= 0 && x < MazeW then tiles(x)(y) = tile
    // the stand of the winners
    for x <- xStart - 1 to xStart + xStep * (n - 1) + 1 do
      put(x, 6, RightUp)
      put(x, 7, RightUp)
      put(x, 8, RightDown)
    for k <- 0 until n do
      scoreX(k) = (xStart + xStep * k) * BlockWidth
      scoreY(k) = 4 * BlockHeight + 6 * BaseY
    // the others, team by team, each on a small stand
    var j = 0
    for i <- 0 until numPlayers do
      val t = team(players(i))
      if t != lastTeam then
        val x = 7 + teamStart(t) - s + placed(t) * 2
        placed(t) += 1
        put(x, 10, LeftUp)
        put(x, 11, LeftDown)
        if placed(t) < size(t) then
          put(x + 1, 10, LeftUp)
          put(x + 1, 11, LeftDown)
        if n + j < MaxPlayer then
          scoreX(n + j) = x * BlockWidth
          scoreY(n + j) = 9 * BlockHeight + 4 * BaseY
        j += 1
    val d = start(game)
    var names = ""
    var k = 0
    j = 0
    for i <- 0 until numPlayers do
      val ps = players(i)
      if ps.team == lastTeam then
        if k > 0 then names += " & "
        names += d.names(i)
        showPlayer(d, ps, scoreX(k), scoreY(k), Anime.BigWinner)
        k += 1
      else
        val anime =
          if ps.inActive != 0 then Anime.StopUp
          else if ps.victories == 0 then Anime.DamagedDown
          else Anime.Looser
        showPlayer(d, ps, scoreX(n + j), scoreY(n + j), anime)
        j += 1
    extras = Vector(
      d.createText(
        names,
        (30 - n * 3) * BlockWidth / 4,
        49 * BlockHeight / 6,
        n * 3 * BlockWidth / 2,
        2 * BlockHeight / 3,
        NameStyle
      )
    )
    // the players of the original can have their own message here; this is the default one
    d.resetStatusBar(players, "CONGRATULATIONS!")
    // ShowLaOla: the wave goes through the audience
    for sp <- audience do
      sp.data = LaOla
      sp.phase = (2 * LaOla.length - 2 * sp.x / BlockWidth + rng.number(5)) % LaOla.length
      sp.sprite = d.createPlayer(sp.team, sp.x, sp.y, sp.data(sp.phase))
    d.play(Sound.Finale, Sound.MiddlePosition)
    finale = true

  /** ScoreUpdateWindow: one frame of the audience. To call for each frame while the score board or
    * the winner is shown.
    */
  def animate(): Unit =
    val d = display
    if d != null then
      d.clearSounds()
      for s <- audience do
        val sprite = s.sprite
        if sprite != null then sprite.anime = s.data(s.phase)
        s.phase = (s.phase + 1) % s.data.length
      d.shuffle()

  /** Takes away the audience, the trophies and the names. The original also stops the music of the
    * winner here.
    */
  def hide(): Unit =
    val d = display
    if d != null then
      d.clearSounds()
      extras.foreach(d.delete)
      for s <- audience do
        val sprite = s.sprite
        if sprite != null then d.delete(sprite)
        s.sprite = null
      if finale then d.stopSound(Sound.Finale)
    finale = false
    extras = Vector.empty
    display = null

object ScoreBoard:

  // the tiles of the score board, in the order of `Pictures`
  private val RightUp = 0
  private val RightDown = 1
  private val MidUp = 2
  private val MidDown = 3
  private val LeftUp = 4
  private val LeftDown = 5
  private val Floor = 6
  private val Step = 7
  private val Drop = 8

  /** the default players of the original: the audience looks like them */
  val DefaultPlayers = 6

  /** SCORE_NAME_WIDTH and SCORE_NAME_HEIGHT */
  val NameWidth: Int = 2 * BlockWidth + 4 * BaseX
  val NameHeight: Int = 5 * BaseY

  /** FF_White | FF_Medium | FF_Boxed */
  val NameStyle: Int = 0x04 | 0x01 | 0x08

  /** graphicsScoreBoard: the pictures of the squares, in the place of those of a level. */
  val Pictures: Vector[BlockPicture] =
    import XbColor.*
    Vector(
      BlockPicture("score_right_up", Black, LightSteelBlue, Black),
      BlockPicture("score_right_down", Black, FireBrick1, Black),
      BlockPicture("score_mid_up", Black, SpringGreen, LightSteelBlue),
      BlockPicture("score_mid_down", Black, FireBrick1, LightSteelBlue),
      BlockPicture("score_left_up", Black, SpringGreen, LightSteelBlue),
      BlockPicture("score_left_down", Black, FireBrick1, LightSteelBlue),
      BlockPicture("score_floor", Black, SpringGreen, Black),
      BlockPicture("score_step", Black, FireBrick1, LightSteelBlue),
      BlockPicture("score_drop", Black, FireBrick1, SpringGreen),
      BlockPicture("score_floor", Black, Black, Black),
      BlockPicture("score_floor", RoyalBlue, RoyalBlue, RoyalBlue)
    )

  // the animations of the audience (introdat.c)
  private def still(n: Int): Vector[Int] = Vector.fill(n)(Anime.StopDown)

  val Winner: Vector[Int] = Game.WinnerAnime

  val Looser: Vector[Int] =
    import Anime.{Looser as L, Looser1 as L1, Looser2 as L2}
    Vector(L, L, L1, L1, L, L, L, L2, L2, L)

  /** the spectators who are for nobody: they jump once, or shake their head, then wait */
  val OtherWinner: Vector[Int] = Winner ++ still(32)
  val OtherLooser: Vector[Int] = Looser ++ still(32)

  val LaOla: Vector[Int] =
    import Anime.{StopDown as S, Winner as W, Winner2 as W2, Winner3 as W3}
    Vector(S, W3, W2, W, W, W, W, W2, W3, S) ++ still(22)
