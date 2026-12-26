package org.bruchez.olivier.xblast.client

import scala.scalajs.js

import org.scalajs.dom

import org.bruchez.olivier.xblast.media.{Frame, Pack, Painter, PlayerLook}
import org.bruchez.olivier.xblast.sim.{Bots, Game, GameSetup, LevelConfig, ScoreBoard}

/** What all the games of the page share: the files, the canvas, the sounds and the keyboard. */
final class Stage(
    val levels: Pack,
    val painter: Painter,
    val screen: Screen,
    val audio: Audio,
    val keys: Keys,
    val status: dom.Element
):
  val frame = new Frame(Painter.Width, Painter.Height)
  val levelNames: Vector[String] = levels.names.filter(_.endsWith(".xal")).toVector

  /** What is on the screen, said next to the title of the page: a local game, an online match, a
    * replay. A player must see at once whether the game is played on the server.
    */
  def mode(text: String, online: Boolean = false): Unit =
    val label = dom.document.getElementById("mode")
    if label != null then
      label.textContent = text
      label.classList.toggle("online", online)

/** A local game: the player at the keyboard against bots of the original, one level after the
  * other, at 20 frames per second like the original.
  *
  * @param only
  *   a level to play again and again, for the level editor; or none: levels chosen at random
  */
final class LocalGame(stage: Stage, settings: Settings, only: Option[LevelConfig] = None):
  import LocalGame.*
  import stage.{audio, frame, keys, painter, screen, status}

  private val players = settings.players
  private val names =
    settings.name +: GameSetup.DefaultNames.slice(1, players).filter(_ != settings.name)
  private val setup = GameSetup(Vector.fill(players)(0), settings.lives, names = names)
  private val bots = new Bots(randomSeed())

  private var levelFile = ""
  private var game: Game = nextGame(None)
  private var scoreBoard = new ScoreBoard(players, settings.wins, randomSeed())
  // the team that won the level played last
  private var lastTeam = 0
  // before the level, the level itself, the winners who jump, the score board, and at the end
  // of the game its winner
  private var phase = Intro
  private var paused = false
  private var stopped = false
  private var last = js.Date.now()

  private def randomSeed(): Int = (js.Math.random() * 0x7fffffff).toInt

  /** A level for this number of players, chosen at random. */
  private def randomLevel(): (String, LevelConfig) =
    def pick(suits: LevelConfig => Boolean, tries: Int): Option[(String, LevelConfig)] =
      Iterator
        .fill(tries)(stage.levelNames((js.Math.random() * stage.levelNames.length).toInt))
        .flatMap { name =>
          for
            bytes <- stage.levels.file(name)
            level <- LevelConfig.parse(new String(bytes, "ISO-8859-1")).toOption
            if suits(level)
          yield name -> level
        }
        .nextOption()
    def forUs(level: LevelConfig): Boolean =
      (level.gameMode & (1 << (players - 1))) != 0 && (level.gameMode & SingleMode) != 0
    // if no level says that it is for this number of players, any level
    only
      .map("your level" -> _)
      .orElse(pick(forUs, 400))
      .orElse(pick(_ => true, 400))
      .getOrElse(sys.error("no level can be read"))

  private def nextGame(previous: Option[Game]): Game =
    val (name, level) = randomLevel()
    painter.level(level.blocks)
    levelFile = name.stripSuffix(".xal")
    status.textContent = s"${keys.labels("bomb")} to start"
    val next = previous.fold(new Game(level, setup, randomSeed()))(_.next(level, randomSeed()))
    next.levelIntro()
    next

  /** The level is over: the result, then the winners jump until the player goes on. */
  private def endLevel(): Unit =
    game.result()
    lastTeam = game.storeResult()
    game.levelEnd(lastTeam)
    audio.play(game.display.sounds)
    phase = Result
    paused = false
    status.textContent = s"${keys.labels("bomb")} to go on"

  /** One frame. */
  private def step(): Unit =
    val mine = keys.action()
    val confirm = (mine & Keys.BombBit) != 0
    phase match
      case Intro =>
        if confirm then
          phase = Playing
          status.textContent = s"${game.level.name} ($levelFile)"
      case Playing =>
        if !paused then
          val actions = bots.actions(game, _ != Human).updated(Human, mine)
          game.step(actions)
          audio.play(game.display.sounds)
          if game.finished then endLevel()
      case Result =>
        game.animateWinner()
        if confirm then
          audio.stopAll()
          painter.level(ScoreBoard.Pictures)
          scoreBoard.show(game, lastTeam)
          audio.play(game.display.sounds)
          phase = Scores
      case Scores =>
        scoreBoard.animate()
        if confirm then
          audio.stopAll()
          if game.gameOver(settings.wins) then
            scoreBoard.showWinner(game, lastTeam)
            audio.play(game.display.sounds)
            phase = Winner
            status.textContent = s"${keys.labels("bomb")} for a new game"
          else
            scoreBoard.hide()
            game = nextGame(Some(game))
            phase = Intro
      case Winner =>
        scoreBoard.animate()
        if confirm then
          scoreBoard.hide()
          audio.stopAll()
          // a new game: nobody has a victory
          game = nextGame(None)
          scoreBoard = new ScoreBoard(players, settings.wins, randomSeed())
          phase = Intro

  /** The lines over the map: the level before it starts, or the pause. */
  private def banner: Vector[String] =
    if phase == Intro then LevelTexts.banner(game.level)
    else if paused then Vector("Pause")
    else Vector.empty

  /** Before the level, the three boxes of the original: what the players start with, how the level
    * behaves, and its extras.
    */
  private def boxes: Vector[(String, Vector[String])] =
    if phase != Intro then Vector.empty else LevelTexts.boxes(game.level)

  private def tick(): Unit =
    if !stopped then
      val now = js.Date.now()
      // the frames that are due, a few at most: a tab that was hidden does not catch up
      var due = math.min(((now - last) / FrameMillis).toInt, 4)
      if due > 0 then
        last = if due == 4 then now else last + due * FrameMillis
        while due > 0 do
          step()
          due -= 1
        painter.paint(game.display, frame)
        screen.show(frame, painter.texts(game.display), banner, boxes)
      dom.window.requestAnimationFrame(_ => tick())

  /** For tests in the browser: where the players are. */
  private def debug(): js.Any =
    js.Dynamic.literal(
      gameTime = game.gameTime,
      phase = phase,
      message = game.resultMessage,
      audio = audio.state,
      sounds = audio.started,
      names = js.Array(names*),
      players = js.Array(game.players.toSeq.map { p =>
        js.Dynamic.literal(x = p.x, y = p.y, lives = p.lives, victories = p.victories)
      }*)
    )

  def start(): Unit =
    stage.mode(if only.isEmpty then "Local game against bots" else "Local game: your level")
    // the player with the chosen shape, the bots, and for the audience of the score board the
    // other default players of the original
    painter.players(Vector.tabulate(ScoreBoard.DefaultPlayers) { p =>
      if p == Human then PlayerLook.defaults(p).copy(shape = settings.shape)
      else PlayerLook.defaults(p)
    })
    keys.reset()
    keys.onCommand = {
      case "pause" => if phase == Playing then paused = !paused
      case "next"  => if phase == Playing then endLevel()
      case _       => ()
    }
    dom.window.asInstanceOf[js.Dynamic].xblastDebug = (() => debug()): js.Function0[js.Any]
    tick()

  /** The game is given up: nothing more is drawn or played. */
  def stop(): Unit =
    stopped = true
    audio.stopAll()

object LocalGame:
  val Human = 0
  val FrameMillis = 50.0

  // the phases of a level
  val Intro = 0
  val Playing = 1
  val Result = 2
  val Scores = 3
  val Winner = 4

  /** [info] gameMode: the letter S, a game of single players */
  val SingleMode: Int = 1 << 6
