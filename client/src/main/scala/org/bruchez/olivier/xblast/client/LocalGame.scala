package org.bruchez.olivier.xblast.client

import scala.scalajs.js

import org.scalajs.dom

import org.bruchez.olivier.xblast.media.{Frame, Pack, Painter, PlayerLook}
import org.bruchez.olivier.xblast.sim.{Bots, Game, GameSetup, LevelConfig, ScoreBoard}

/** A local game: the player at the keyboard against bots of the original, one level after the
  * other, at 20 frames per second like the original.
  */
final class LocalGame(
    images: Pack,
    levels: Pack,
    sounds: Pack,
    canvas: dom.html.Canvas,
    status: dom.Element
):
  import LocalGame.*

  private val setup = GameSetup(Vector.fill(Players)(0), Lives, names = Names)
  private val painter = new Painter(images.file)
  private val screen = new Screen(canvas, painter.textTexture)
  private val frame = new Frame(Painter.Width, Painter.Height)
  private val audio = new Audio(sounds)
  private val keys = new Keys(dom.window)
  private val bots = new Bots(randomSeed())

  private val levelNames = levels.names.filter(_.endsWith(".xal"))
  private var levelFile = ""
  private var game: Game = nextGame(None)
  private var scoreBoard = new ScoreBoard(Players, Wins, randomSeed())
  // the team that won the level played last
  private var lastTeam = 0
  // before the level, the level itself, the winners who jump, the score board, and at the end
  // of the game its winner
  private var phase = Intro
  private var paused = false
  private var last = js.Date.now()

  keys.onFirstKey = () => audio.unlock()
  keys.onKey = {
    case "p" => if phase == Playing then paused = !paused
    case "n" => if phase == Playing then endLevel()
    case _   => ()
  }
  // the players of the game, and the other players of the original for the audience
  painter.players(Vector.tabulate(ScoreBoard.DefaultPlayers)(PlayerLook.defaults))

  private def randomSeed(): Int = (js.Math.random() * 0x7fffffff).toInt

  /** A level for this number of players, chosen at random. */
  private def randomLevel(): (String, LevelConfig) =
    var found: Option[(String, LevelConfig)] = None
    while found.isEmpty do
      val name = levelNames((js.Math.random() * levelNames.length).toInt)
      for
        bytes <- levels.file(name)
        level <- LevelConfig.parse(new String(bytes, "ISO-8859-1")).toOption
        if (level.gameMode & (1 << (Players - 1))) != 0 && (level.gameMode & SingleMode) != 0
      do found = Some(name -> level)
    found.get

  private def nextGame(previous: Option[Game]): Game =
    val (name, level) = randomLevel()
    painter.level(level.blocks)
    levelFile = name.stripSuffix(".xal")
    status.textContent = "Space or Enter to start"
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
    status.textContent = "Space or Enter to go on"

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
          if game.gameOver(Wins) then
            scoreBoard.showWinner(game, lastTeam)
            audio.play(game.display.sounds)
            phase = Winner
            status.textContent = "Space or Enter for a new game"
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
          scoreBoard = new ScoreBoard(Players, Wins, randomSeed())
          phase = Intro

  /** The lines over the map: the level before it starts, or the pause. */
  private def banner: Vector[String] =
    if phase == Intro then
      val level = game.level
      Vector(level.name, s"created by ${level.author}", level.hint).filter(_.trim.nonEmpty)
    else if paused then Vector("Pause")
    else Vector.empty

  private def tick(): Unit =
    val now = js.Date.now()
    // the frames that are due, a few at most: a tab that was hidden does not catch up
    var due = math.min(((now - last) / FrameMillis).toInt, 4)
    if due > 0 then
      last = if due == 4 then now else last + due * FrameMillis
      while due > 0 do
        step()
        due -= 1
      painter.paint(game.display, frame)
      screen.show(frame, painter.texts(game.display), banner)
    dom.window.requestAnimationFrame(_ => tick())

  /** For tests in the browser: where the players are. */
  private def debug(): js.Any =
    js.Dynamic.literal(
      gameTime = game.gameTime,
      phase = phase,
      message = game.resultMessage,
      audio = audio.state,
      sounds = audio.started,
      players = js.Array(game.players.toSeq.map { p =>
        js.Dynamic.literal(x = p.x, y = p.y, lives = p.lives, victories = p.victories)
      }*)
    )

  def start(): Unit =
    canvas.focus()
    dom.window.asInstanceOf[js.Dynamic].xblastDebug = (() => debug()): js.Function0[js.Any]
    tick()

object LocalGame:
  val Players = 4
  val Human = 0
  val Lives = 3

  /** The victories that win the game: 3, or the number given in the address of the page
    * (`?wins=5`), from 1 to 9.
    */
  val Wins: Int =
    val asked = new dom.URLSearchParams(dom.window.location.search).get("wins")
    Option(asked).flatMap(_.toIntOption).filter(n => n >= 1 && n <= 9).getOrElse(3)
  val Names: Vector[String] = Vector("You", "Norbert", "Rodi", "Harald")
  val FrameMillis = 50.0

  // the phases of a level
  val Intro = 0
  val Playing = 1
  val Result = 2
  val Scores = 3
  val Winner = 4

  /** [info] gameMode: the letter S, a game of single players */
  val SingleMode: Int = 1 << 6
