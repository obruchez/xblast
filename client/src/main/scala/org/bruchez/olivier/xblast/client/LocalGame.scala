package org.bruchez.olivier.xblast.client

import scala.scalajs.js

import org.scalajs.dom

import org.bruchez.olivier.xblast.media.{Frame, Pack, Painter, PlayerLook}
import org.bruchez.olivier.xblast.sim.{Bots, Game, GameSetup, LevelConfig, PlayerConst}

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
  private var game: Game = nextGame(None)
  // frames left to show the result of a level, 0 while the level is played
  private var pause = 0
  private var banner = ""
  private var paused = false
  private var last = js.Date.now()

  keys.onFirstKey = () => audio.unlock()
  keys.onKey = {
    case "p" => paused = !paused
    case "n" => if pause == 0 then endLevel(skipped = true)
    case _   => ()
  }
  painter.players(Vector.tabulate(Players)(PlayerLook.defaults))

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
    status.textContent = s"${level.name} (${name.stripSuffix(".xal")})"
    previous.fold(new Game(level, setup, randomSeed()))(_.next(level, randomSeed()))

  private def endLevel(skipped: Boolean): Unit =
    game.result()
    val team = game.storeResult()
    val winner = game.players.indexWhere(p => p.team == team && team != PlayerConst.TeamNoWinner)
    banner =
      if skipped then "Next level"
      else if winner < 0 then "Draw"
      else s"${Names(winner)} wins"
    pause = if skipped then 10 else ResultFrames
    audio.stopAll()

  /** One frame of the game. */
  private def step(): Unit =
    if pause > 0 then
      pause -= 1
      if pause == 0 then
        banner = ""
        game = nextGame(Some(game))
    else
      val actions = bots.actions(game, _ != Human).updated(Human, keys.action())
      game.step(actions)
      audio.play(game.display.sounds)
      if game.finished then endLevel(skipped = false)

  private def tick(): Unit =
    val now = js.Date.now()
    // the frames that are due, a few at most: a tab that was hidden does not catch up
    var due = math.min(((now - last) / FrameMillis).toInt, 4)
    if due > 0 then
      last = if due == 4 then now else last + due * FrameMillis
      if !paused then
        while due > 0 do
          step()
          due -= 1
      painter.paint(game.display, frame)
      screen.show(frame, painter.texts(game.display), if paused then "Pause" else banner)
    dom.window.requestAnimationFrame(_ => tick())

  /** For tests in the browser: where the players are. */
  private def debug(): js.Any =
    js.Dynamic.literal(
      gameTime = game.gameTime,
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
  val Names: Vector[String] = Vector("You", "Norbert", "Rodi", "Harald")
  val FrameMillis = 50.0

  /** how long the result of a level stays, in frames */
  val ResultFrames = 50

  /** [info] gameMode: the letter S, a game of single players */
  val SingleMode: Int = 1 << 6
