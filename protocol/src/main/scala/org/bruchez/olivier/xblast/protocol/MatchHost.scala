package org.bruchez.olivier.xblast.protocol

import scala.collection.mutable

import org.bruchez.olivier.xblast.sim.{Bots, Game}

/** A match on the side of the server: the only place where the game is decided.
  *
  * The server calls `tick` at a fixed pace, 20 times per second. Each frame takes the keys that
  * have arrived: a key that comes late counts for the next frame, and a player who sends nothing
  * stands still. The messages that `tick` returns go to all the clients, who play the same game
  * from them (see `MatchView`).
  *
  * No clock, no network and no chance in here: the same calls give the same match.
  *
  * @param levels
  *   the level files, by name
  * @param choose
  *   the name and the seed of the level with this number (0 for the first one). The level must be
  *   one of `levels` and must be readable
  * @param botSeed
  *   for the random choices of the bots
  * @param texts
  *   the levels of `levels` that the clients do not have: their text goes out when the match starts
  */
final class MatchHost(
    val setup: MatchSetup,
    levels: String => Option[LevelFile],
    choose: Int => (String, Int),
    botSeed: Int,
    texts: Vector[LevelFile] = Vector.empty
):
  import MatchHost.*
  import ServerMessage.*

  require(setup.valid, "wrong match")

  private val players = setup.players
  private val bots = new Bots(botSeed)
  private val queues = Array.fill(players)(Vector.empty[Int])
  private val present = Array.fill(players)(true)
  private val ready = new Array[Boolean](players)
  private val dropped = new Array[Boolean](players)

  private var current: Option[Game] = None
  private var index = -1
  private var state = MatchPhase.Idle
  private var waited = 0

  // what happened so far: the levels that are over, then the level that is played
  private var past = Vector.empty[ServerMessage]
  private var levelStart: Option[ServerMessage] = None
  private val levelActions = mutable.ArrayBuffer.empty[Int]

  def phase: MatchPhase = state

  /** The level that is played, or that was played last. */
  def game: Option[Game] = current

  /** The number of that level: 0 for the first one, -1 before the match starts. */
  def levelIndex: Int = index

  /** The connection of a player comes or goes. A player without connection stands still, and is out
    * of the match from the next level on.
    */
  def connect(player: Int, here: Boolean): Unit =
    if player >= 0 && player < players then present(player) = here

  /** A key of a player: see `ClientMessage.Input`. */
  def input(player: Int, action: Int): Unit =
    if player >= 0 && player < players && !setup.bots(player) && !dropped(player) then
      state match
        case MatchPhase.Intro =>
          if (action & BombBit) != 0 then ready(player) = true
        case MatchPhase.Playing =>
          // a few keys can wait for their frame; after that the oldest ones are lost
          queues(player) = (queues(player) :+ (action & 0xff)).takeRight(MaxQueue)
        case _ => ()

  private def startLevel(): Vector[ServerMessage] =
    index += 1
    val (name, seed) = choose(index)
    val file = levels(name).getOrElse(throw new IllegalArgumentException(s"no level $name"))
    val level =
      file.config.fold(e => throw new IllegalArgumentException(s"level $name: $e"), identity)
    current = Some(current match
      case None           => new Game(level, setup.gameSetup, seed)
      case Some(previous) => previous.next(level, seed))
    for p <- 0 until players do
      queues(p) = Vector.empty
      ready(p) = false
    val start = LevelStart(index, name, file.hash, seed)
    levelStart = Some(start)
    levelActions.clear()
    state = MatchPhase.Intro
    waited = 0
    Vector(start)

  /** The match starts: its first level. */
  def start(): Vector[ServerMessage] =
    require(state == MatchPhase.Idle, "the match has started")
    val sent = texts.map(file => LevelText(file.name, file.text))
    // a part of the history: somebody who comes later, or a replay, needs the texts too
    past ++= sent
    sent ++ startLevel()

  private def waiting(player: Int): Boolean =
    !setup.bots(player) && !dropped(player) && present(player) && !ready(player)

  private def frame(game: Game): Vector[ServerMessage] =
    val botKeys = bots.actions(game, setup.bots)
    val actions = Vector.tabulate(players) { p =>
      if setup.bots(p) then botKeys(p)
      else
        val key = queues(p).headOption.getOrElse(0)
        queues(p) = queues(p).drop(1)
        key
    }
    game.step(actions)
    levelActions ++= actions
    val time = game.gameTime
    var out = Vector[ServerMessage](Frames(time, actions))
    if game.finished then
      // the state at the end of the level is always checked: by the clients, and by whoever
      // plays the match again later
      val check = Check(time, game.state.hash)
      game.result()
      val end = LevelEnd(game.storeResult())
      out = out :+ check :+ end
      past = past ++ levelStart ++ Vector(Frames(1, levelActions.toVector), check, end)
      levelStart = None
      levelActions.clear()
      state = MatchPhase.Ended
      waited = 0
    else if time % CheckEvery == 0 then out :+= Check(time, game.state.hash)
    out

  /** After a level: the players without connection leave, then the next level or the end. */
  private def afterLevel(game: Game): Vector[ServerMessage] =
    // when the match is decided, nobody leaves it any more
    val gone =
      if game.maxNumWins >= setup.wins then Vector.empty
      else (0 until players).filter(p => !setup.bots(p) && !present(p) && !dropped(p))
    for p <- gone do
      dropped(p) = true
      game.drop(p)
    val leaving = gone.map(Dropped(_)).toVector
    past = past ++ leaving
    if game.gameOver(setup.wins) then
      state = MatchPhase.Over
      past :+= MatchEnd
      leaving :+ MatchEnd
    else leaving ++ startLevel()

  /** True if the player left the match before it was decided. */
  def left(player: Int): Boolean = dropped(player)

  /** One frame of time: 50 milliseconds. Gives what all the clients must receive, in order. */
  def tick(): Vector[ServerMessage] =
    state match
      case MatchPhase.Intro =>
        waited += 1
        // everybody is ready, or the time is over
        if waited >= IntroFrames || !(0 until players).exists(waiting) then
          state = MatchPhase.Playing
        Vector.empty
      case MatchPhase.Playing => frame(current.get)
      case MatchPhase.Ended   =>
        waited += 1
        if waited >= EndFrames + ScoreFrames then afterLevel(current.get) else Vector.empty
      case _ => Vector.empty

  /** Everything that happened in the match so far, in a few messages: a client that comes late, or
    * that lost its way, plays them and is where the others are. It is also the whole match for a
    * replay.
    */
  def history: Vector[ServerMessage] =
    past ++ levelStart ++
      (if levelActions.isEmpty then Vector.empty else Vector(Frames(1, levelActions.toVector)))

object MatchHost:
  val BombBit = 0x08

  /** the keys of one player that can wait for their frame */
  val MaxQueue = 6

  /** a check of the state every second */
  val CheckEvery = 20

  /** how long the level is shown before it starts, if the players do not all say that they are
    * ready (TIMEOUT_LEVEL_INTRO of the original: 15 seconds)
    */
  val IntroFrames = 300

  /** the winners jump (TIMEOUT_LEVEL_END: 3 seconds), then the score board (TIMEOUT_SCOREBOARD: 6
    * seconds)
    */
  val EndFrames = 60
  val ScoreFrames = 120
