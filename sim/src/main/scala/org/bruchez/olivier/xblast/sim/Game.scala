// From level.c, player.c, shrink.c and scramble.c of XBlast TNT 2.10.4, (C) by Oliver Vogel and
// the XBlast TNT team. GPL-2.0-or-later.
package org.bruchez.olivier.xblast.sim

import Geom.*

/** Who plays a level, and with which options.
  *
  * @param teams
  *   for each player: 0 for no team, or the team from 1 to 3
  * @param lives
  *   lives of each player
  * @param useRecLives
  *   use the number of lives that the level recommends, if it has one
  * @param welcomeMessages
  *   how many players have a welcome message: the original draws one random number for each
  * @param turnStep
  *   the "turn step" option of the players, 0 by default
  * @param names
  *   the names of the players, for the messages; the names of the original when empty
  * @param choiceDefaultBomb
  *   for the first level of a game: the default bomb type that the start extra "choicebombtype"
  *   begins with. The original uses the one of the level played before, and 0 at first
  */
final case class GameSetup(
    teams: Vector[Int],
    lives: Int,
    useRecLives: Boolean = false,
    welcomeMessages: Int = 0,
    choiceDefaultBomb: Int = 0,
    turnStep: Int = 0,
    names: Vector[String] = Vector.empty
):
  def numPlayers: Int = teams.length

  /** The name of a player, for the messages: the names of the original when none is given. */
  def name(player: Int): String = names.lift(player).getOrElse(GameSetup.DefaultNames(player))

  /** How far from the middle of a square a player can still turn back at once (game.c). */
  def turnX: Int = turnStep * BaseX
  def turnY: Int = turnStep * BaseY

object GameSetup:
  /** The default players of the original (cfg_player.c). */
  val DefaultNames: Vector[String] = Vector("Olli", "Norbert", "Rodi", "Harald", "Alex", "Olaf")

  /** A game without teams. */
  def apply(numPlayers: Int, lives: Int): GameSetup = GameSetup(Vector.fill(numPlayers)(0), lives)

/** One level being played: the whole state of the game.
  *
  * @param previous
  *   the level that the same players played just before, if this is not the first level of their
  *   game: the players keep their victories, and a few other things stay (see `next`)
  */
final class Game(
    val level: LevelConfig,
    val setup: GameSetup,
    seed: Int,
    private[sim] val previous: Option[Game] = None
):

  require(setup.numPlayers >= 1 && setup.numPlayers <= MaxPlayer)

  val rng: Rng = Rng.seeded(seed)

  /** The same players from the first level of a game to the last one. */
  val players: Array[Player] = previous match
    case Some(game) => game.players
    case None       => Array.tabulate(setup.numPlayers)(new Player(_))

  /** What the screen shows and the sounds: one object from the first level to the last one. */
  val display: Display = previous match
    case Some(game) => game.display
    case None       => new Display(Vector.tabulate(setup.numPlayers)(setup.name))
  val map: MapState = new MapState(this)
  val bombs: Bombs = new Bombs(this)
  val logic: PlayerLogic = new PlayerLogic(this)
  val specials: Specials = new Specials(this)

  // shrink.c: the next step of the shrink. The two sound flags do nothing in the game, but the
  // oracle writes the first one in the state.
  private var shrinkPtr = 0
  private val shrinkPtr1 = 0
  // the original never resets the first flag: it goes on from one level to the next
  private var soundFlipflop: Boolean = previous.forall(_.soundFlipflop)
  private var playShrink = true
  // the original keeps the sound of the last shrink that chose one
  private val shrinkSound: Int =
    if level.shrinkSound >= 0 then level.shrinkSound
    else previous.fold(Sound.Spiral)(_.shrinkSound)

  /** The place of the next step of the shrink in `level.shrinkTable`. For the bots. */
  private[sim] def shrinkPosition: Int = shrinkPtr

  /** The number of the frame played last; 0 before the first one. */
  var gameTime: Int = 0

  /** How many teams are still in the game. */
  var numActive: Int = 0

  if previous.isEmpty then initPlayers()
  configLevelPlayers()
  map.configLevel()
  display.resetStatusBar(players, level)
  welcomePlayers()
  numActive = players.filter(_.inActive == 0).map(_.team).distinct.length

  /** Plays one frame.
    *
    * @param actions
    *   one byte for each player, in the format of the original (action.c): bits 0 to 2 for the
    *   direction, 0x08 for a bomb, 0x10 for the special key
    */
  def step(actions: IndexedSeq[Int]): Unit =
    require(actions.length == players.length)
    gameTime += 1
    display.clearSounds()
    turn()
    evalActions(actions)
    // GameUpdateWindow
    display.shuffle()
    display.drawMap(map)
    map.clearRedrawMap()

  /** True when the level is over: time is up, or one team at most is left and nothing burns. */
  def finished: Boolean =
    !(gameTime < GameTime && numActive > 0 && (numActive > 1 || bombs.numberOfExplosions != 0))

  /** The next level of the same game, with the same players. To call after `result` and
    * `storeResult`.
    */
  def next(level: LevelConfig, seed: Int): Game =
    finish()
    new Game(level, setup, seed, Some(this))

  /** FinishLevel: the bombs that are left go away, and each one still blasts the blocks next to it.
    * The map of the next level starts from this one (see MapState). `next` does it; the score board
    * does it before, to show a screen without bombs.
    */
  def finish(): Unit = bombs.deleteAllExplosions()

  /** The player leaves the game for good, between two levels (UpdatePlayerLink of the server of the
    * original, for a player whose connection is lost).
    */
  def drop(player: Int): Unit =
    val ps = players(player)
    ps.inActive = 1
    ps.lives = 0

  /** The second LevelResult of the original, after `result`: counts the victory of the winning
    * team. Gives this team, or TeamNoWinner.
    */
  def storeResult(): Int = levelResult(store = true)

  /** LevelResult: ends the level and gives the team that won, or TeamNoWinner. */
  def result(): Int = levelResult(store = false)

  private def levelResult(store: Boolean): Int =
    var lastTeam = PlayerConst.TeamNoWinner
    var numWinners = 0
    var i = 0
    while i < players.length do
      val ps = players(i)
      if ps.dying != 0 then
        ps.dying = 0
        ps.lives -= 1
      if ps.lives > 0 then
        numWinners += 1
        if lastTeam == PlayerConst.TeamNoWinner then lastTeam = ps.team
        else if lastTeam != PlayerConst.TeamLocalAsync && lastTeam != ps.team then
          lastTeam = PlayerConst.TeamLocalAsync
      i += 1
    if gameTime < GameTime - 1 && lastTeam != PlayerConst.TeamNoWinner &&
      lastTeam != PlayerConst.TeamLocalAsync
    then
      if store then players.foreach(ps => if ps.team == lastTeam then ps.victories += 1)
      // with several winners of one team, the original draws who says the winning message
      val alive = players.indices.filter(players(_).lives > 0)
      val speaker = if numWinners != 1 then alive(rng.number(numWinners)) else alive.head
      resultMessage = s"${display.names(speaker)} wins"
    else if gameTime >= GameTime - 1 then resultMessage = "Out of Time"
    else if lastTeam == PlayerConst.TeamNoWinner then resultMessage = "Draw Game"
    else resultMessage = "Local async"
    lastTeam

  /** The most victories that a player has (RunLocalGame). */
  def maxNumWins: Int = players.map(_.victories).max

  /** RunLocalGame: the game of several levels is over when a player has `numWins` victories, or
    * when one player at most is still in the game.
    */
  def gameOver(numWins: Int): Boolean =
    players.count(_.inActive == 0) <= 1 || maxNumWins >= numWins

  /** The message of the last `result` or `storeResult`: who wins, "Draw Game" or "Out of Time".
    * (The players of the original can have their own winning message; not here yet.)
    */
  var resultMessage: String = ""

  // ---- after the level (intro.c). The oracle does not play this part: it is not checked
  // against the original ----

  private var winnerSprites = Vector.empty[Sprite]
  private var winnerCount = 0

  /** LevelIntro: shows the map of the level and the players where they start, before the first
    * frame. Without it, the screen still shows the level played before.
    */
  def levelIntro(): Unit =
    players.foreach { ps =>
      val sprite = display.playerSprites(ps.index)
      display.move(sprite, ps.x, ps.y)
      sprite.mode = if ps.inActive != 0 then Sprite.Unmapped else Sprite.Mapped
      sprite.anime = Anime.StopDown
    }
    display.drawMap(map)

  /** LevelEnd: shows the message of the result, plays the sound of the victory, and chooses who
    * jumps: all the players of the winning team. To call after `storeResult`, with the team that it
    * gave.
    */
  def levelEnd(lastTeam: Int): Unit =
    // the players get their own colours back
    players.foreach(ps => display.playerSprites(ps.index).index = ps.index)
    winnerCount = 0
    winnerSprites =
      players.toVector.filter(_.team == lastTeam).map(ps => display.playerSprites(ps.index))
    display.clearSounds()
    display.setMessage(resultMessage, perm = true)
    display.stopSounds()
    display.play(Sound.Won, Sound.MiddlePosition)

  /** LevelAnimateWinner: one frame of the jump of the winners. To call for each frame after
    * `levelEnd`, until the players go on.
    */
  def animateWinner(): Unit =
    display.clearSounds()
    winnerSprites.foreach { sprite =>
      sprite.mode = Sprite.Mapped
      sprite.anime = Game.WinnerAnime(winnerCount)
    }
    winnerCount = (winnerCount + 1) % Game.WinnerAnime.length

  /** GameTurn */
  private def turn(): Unit =
    logic.doAllPlayers(gameTime)
    doShrink()
    doScramble()
    bombs.doNastyWalls(gameTime)
    bombs.doBombs()
    bombs.doExplosions()
    bombs.igniteBombs()
    bombs.stunPlayers()
    logic.infectOtherPlayers()
    logic.doEvilIll()
    logic.doJunkie()
    logic.checkPlayerHit()
    display.updateStatusBar(players, gameTime)

  /** DoShrink */
  private def doShrink(): Unit =
    val table = level.shrinkTable
    if gameTime == table(shrinkPtr).time - Shrink.WarnOffset then
      display.play(Sound.Warn, Sound.MiddlePosition)
    while gameTime == table(shrinkPtr).time do
      val s = table(shrinkPtr)
      map.setMazeBlock(s.x, s.y, s.block)
      if playShrink then
        if soundFlipflop then
          display.play(shrinkSound, Sound.position(s.x * BlockWidth))
          soundFlipflop = false
          playShrink = false
        else soundFlipflop = true
      // a solid block kills the players and removes the bomb
      if s.block == Tile.Void || s.block == Tile.Block || s.block == Tile.Extra then
        logic.killPlayerAtGhost(s.block, s.x, s.y)
        bombs.deleteBombAt(s.x, s.y)
      shrinkPtr += 1
    playShrink = true

  /** DoScramble */
  private def doScramble(): Unit =
    if gameTime == level.scrambleDraw.time - Scramble.Raise then
      doSingleScramble(level.scrambleDraw, Tile.BlockRise)
    else if gameTime == level.scrambleDraw.time then
      doSingleScramble(level.scrambleDraw, Tile.Block)
    if gameTime == level.scrambleDel.time then doSingleScramble(level.scrambleDel, Tile.Free)

  /** DoSingleScramble */
  private def doSingleScramble(scramble: ScrambleData, block: Int): Unit =
    var y = 0
    while y < MazeH do
      val row = scramble.rows(y)
      if row != 0 then
        var x = 0
        while x < MazeW do
          if (row & (1 << x)) != 0 then
            map.setMazeBlock(x, y, block)
            if block != Tile.Free then logic.killPlayerAt(x, y)
            // the original gives the square as the position of this sound
            if block == Tile.BlockRise then display.play(Sound.Spiral, x)
          x += 1
      y += 1

  /** GameEvalAction: what the keys of the players do. */
  private def evalActions(actions: IndexedSeq[Int]): Unit =
    import PlayerConst.*
    var checkAbort = false
    var player = 0
    while player < players.length do
      val ps = players(player)
      val value = actions(player)
      if ps.lives > 0 then
        // PlayerActionFromByte
        val suicide = (value & 0x07) == 0x07
        var dir = (value & 0x07) match
          case 1 => Dir.Stop
          case 2 => Dir.Up
          case 3 => Dir.Left
          case 4 => Dir.Down
          case 5 => Dir.Right
          case _ => Dir.Default
        val looser = (value & 0xc0) == 0xc0
        val abort =
          if looser then AbortNone
          else if (value & 0xc0) == 0x80 then AbortCancel
          else if (value & 0xc0) == 0x40 then AbortTrue
          else AbortNone
        if suicide && ps.dying == 0 then
          ps.dying = DeadTime
          ps.lives = 1
        if (value & 0x08) != 0 then logic.dropBomb(ps, BombType.Default)
        if (value & 0x10) != 0 then specials.key(ps)
        if (value & 0x20) != 0 then ps.laola = 6
        if looser then ps.looser = 10
        if abort == AbortCancel then
          if ps.abort != AbortNone then
            display.setMessage(s"${display.names(player)} cancels abort", perm = false)
          ps.abort = AbortNone
        else if abort == AbortTrue then
          display.setMessage(s"Abort requested by ${display.names(player)}", perm = false)
          ps.abort = AbortTrue
          checkAbort = true
        if dir != Dir.Default then
          if ps.illness == Health.IllReverse then
            dir = dir match
              case Dir.Up    => Dir.Down
              case Dir.Down  => Dir.Up
              case Dir.Left  => Dir.Right
              case Dir.Right => Dir.Left
              case other     => other
          if ps.illness == Health.IllReverse2 then
            dir = dir match
              case Dir.Down  => Dir.Left
              case Dir.Up    => Dir.Right
              case Dir.Left  => Dir.Up
              case Dir.Right => Dir.Down
              case other     => other
          ps.dSoll = dir
          // turn back at once
          val sideways = dir == Dir.Right || dir == Dir.Left
          val upDown = dir == Dir.Up || dir == Dir.Down
          ps.dIst match
            case Dir.Up =>
              if (sideways && ps.y % BlockHeight >= BlockHeight - setup.turnY) || dir == Dir.Down
              then ps.dIst = Dir.Down
            case Dir.Down =>
              if (sideways && ps.y % BlockHeight <= setup.turnY) || dir == Dir.Up then
                ps.dIst = Dir.Up
            case Dir.Right =>
              if (upDown && ps.x % BlockWidth <= setup.turnX) || dir == Dir.Left then
                ps.dIst = Dir.Left
            case Dir.Left =>
              if (upDown && ps.x % BlockWidth >= BlockWidth - setup.turnX) || dir == Dir.Right
              then ps.dIst = Dir.Right
            case _ => ()
      player += 1
    // the level stops when all the players who are alive ask for it
    if checkAbort && players.forall(ps => ps.lives <= 0 || ps.abort != AbortNone) then
      display.setMessage("* * Level Aborted * *", perm = true)
      players.foreach { ps =>
        if ps.lives > 0 then
          ps.lives = 1
          ps.dying = DeadTime
      }

  /** InitPlayerStat */
  private def initPlayers(): Unit =
    var i = 0
    while i < players.length do
      val ps = players(i)
      ps.id = i
      ps.disp = PlayerConst.SpmMapped
      ps.team = if setup.teams(i) == 0 then i else setup.teams(i) - 1
      i += 1

  /** ConfigLevelPlayers */
  private def configLevelPlayers(): Unit =
    import PlayerFlags.*
    val numPlayer = players.length
    val pos0 = level.startPositions
    val k = math.min(pos0.length, level.playersAllowed)
    val pl = players.filter(_.inActive == 0).map(_.index)
    val numActive = pl.length
    val pos0Shuffle = Array.tabulate(pos0.length)(identity)
    // who starts where: mix the players, then the positions
    shuffle(pl, numActive)
    shuffle(pos0Shuffle, k)
    val pos = new Array[(Int, Int)](numPlayer)
    var i = 0
    while i < numActive do
      if i < k then pos(pl(i)) = pos0(pos0Shuffle(i))
      else
        // more players than positions: some share one
        val j = math.min(math.max(rng.number(k), 0), k - 1)
        pos(pl(i)) = pos0(j)
      i += 1
    i = 0
    while i < numPlayer do
      val ps = players(i)
      if ps.inActive != 0 then
        ps.x = 0
        ps.y = i * BlockHeight
        display.playerSprites(i).mode = Sprite.Unmapped
      else
        ps.x = pos(i)._1 * BlockWidth
        ps.y = (pos(i)._2 - 1) * BlockHeight
      i += 1
    i = 0
    while i < numPlayer do
      val ps = players(i)
      ps.iniextraFlags = level.initFlags
      ps.revextraFlags = level.revFlags
      val flags = ps.iniextraFlags & Mask
      def has(flag: Int): Int = if flag == flags then 1 else 0
      ps.kick = if (LfKick & ps.iniextraFlags) != 0 then 1 else 0
      ps.invincible = PlayerConst.NewInvincible
      ps.illness = level.initHealth
      ps.health = level.initHealth
      ps.illtime = 0
      ps.junkie = 0
      ps.ghost = 0
      ps.dying = 0
      ps.stunned = 0
      ps.lives =
        if ps.inActive != 0 then 0
        else if setup.useRecLives && level.recLives != 0 then level.recLives
        else setup.lives
      ps.range = level.minRange
      ps.bombs = level.minBombs
      ps.specialBombs = level.specialBombs
      ps.jumpButton = has(LfJump)
      ps.remoteControl = has(LfRc)
      ps.teleport = has(LfTeleport)
      ps.airButton = has(LfAirpump)
      ps.cloaking = if LfCloak == flags then -GameTime else 0
      ps.stop = has(LfStop)
      ps.phantom = if LfPhantom == flags then GameTime else 0
      ps.electrify = if LfElectrify == flags then PlayerConst.ExtraElectrifyCount else 0
      ps.revive = has(LfRevive)
      ps.suckButton = has(LfSuck)
      ps.numExtras = if LfSnipe == flags || LfMorph == flags then 1000 else 0
      ps.speed = 0
      ps.daleif = has(LfDaleif)
      ps.farted = has(LfFart)
      ps.bfarter = has(LfBfart)
      ps.numSnipe = if LfSnipe == flags then 1000 else 0
      ps.numMorph = if LfMorph == flags then 1000 else 0
      ps.daleifing = 0
      ps.abort = PlayerConst.AbortNone
      ps.dIst = Dir.Stop
      ps.dSoll = Dir.Stop
      ps.dLook = Dir.Down
      ps.morphed = 0
      ps.through = has(LfThrough)
      ps.throughCount = if ps.through != 0 then 255 else 0
      ps.evilill = 0
      ps.sniping = 0
      ps.frogger = has(LfFrogger)
      if LfChoice == flags then
        // the first bomb type with a name, from the default bomb of the level played before
        ps.choiceBombType = logic.choiceBombFrom(
          previous.fold(setup.choiceDefaultBomb)(_.level.defaultBomb)
        )
      else ps.choiceBombType = BombType.Count
      i += 1

  /** The shuffle of ConfigLevelPlayers, on the first n values. */
  private def shuffle(values: Array[Int], n: Int): Unit =
    var i = n - 1
    while i > 0 do
      val j = math.min(math.max(rng.number(i + 1), 0), i)
      val m = values(j)
      values(j) = values(i)
      values(i) = m
      i -= 1

  /** WelcomePlayers: the order of the welcome messages uses the random numbers of the game. */
  private def welcomePlayers(): Unit =
    var i = 0
    while i < setup.welcomeMessages do
      rng.number(setup.welcomeMessages)
      i += 1

  /** The state of the game as the oracle writes it: the same numbers in the same order. */
  def state: StateBuffer =
    val out = new StateBuffer
    rng.dump(out)
    out.put(players.length)
    players.foreach(_.dump(out))
    map.dump(out)
    // shrink.c
    out.put(level.shrinkType)
    val noTable = level.shrinkType == ShrinkType.Void
    out.put(if noTable then -1 else shrinkPtr)
    out.put(if noTable then -1 else shrinkPtr1)
    out.put(soundFlipflop)
    // scramble.c
    out.put(level.scrambleDraw.time)
    level.scrambleDraw.rows.foreach(out.put)
    out.put(level.scrambleDel.time)
    level.scrambleDel.rows.foreach(out.put)
    bombs.dump(out)
    out

object Game:

  /** winnerAnime of introdat.c */
  val WinnerAnime: Vector[Int] = Vector(
    Anime.StopDown,
    Anime.Winner3,
    Anime.Winner2,
    Anime.Winner,
    Anime.Winner,
    Anime.Winner2,
    Anime.Winner3,
    Anime.StopDown
  )
