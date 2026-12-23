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
  * @param choiceDefaultBomb
  *   the default bomb type of the level played before, 0 for the first level: the original uses it
  *   for the start extra "choicebombtype"
  */
final case class GameSetup(
    teams: Vector[Int],
    lives: Int,
    useRecLives: Boolean = false,
    welcomeMessages: Int = 0,
    choiceDefaultBomb: Int = 0
):
  def numPlayers: Int = teams.length

object GameSetup:
  /** A game without teams. */
  def apply(numPlayers: Int, lives: Int): GameSetup = GameSetup(Vector.fill(numPlayers)(0), lives)

/** One level being played: the whole state of the game. */
final class Game(val level: LevelConfig, val setup: GameSetup, seed: Int):

  require(setup.numPlayers >= 1 && setup.numPlayers <= MaxPlayer)

  val rng: Rng = Rng.seeded(seed)
  val players: Array[Player] = Array.tabulate(setup.numPlayers)(new Player(_))
  val map: MapState = new MapState(this)
  val bombs: Bombs = new Bombs(this)

  // shrink.c: the next step of the shrink
  private val shrinkPtr = 0
  private val shrinkPtr1 = 0
  private val soundFlipflop = true

  initPlayers()
  configLevelPlayers()
  map.configLevel()
  welcomePlayers()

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
        var h = setup.choiceDefaultBomb
        while !BombType.hasChoiceName(h) do h = (h + 1) % BombType.Count
        ps.choiceBombType = h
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
