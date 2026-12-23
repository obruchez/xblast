package org.bruchez.olivier.xblast.client

import scala.scalajs.js

import org.scalajs.dom

import org.bruchez.olivier.xblast.protocol.{LevelFile, MatchScreen, Replay, ReplayPlayer}

/** A match that is played again from its replay, with a pause and a speed.
  *
  * @param levels
  *   the level files of this client, by name
  * @param onChange
  *   called when the replay stops by itself (its end, or something wrong with it)
  */
final class ReplayGame(
    stage: Stage,
    levels: String => Option[LevelFile],
    replay: Replay,
    onChange: () => Unit
):
  import stage.{keys, status}

  private val screen = new MatchScreen(levels, (js.Math.random() * 0x7fffffff).toInt)
  private val canvas = new MatchCanvas(stage, screen)
  private val player = new ReplayPlayer(replay)
  private var fast = 1
  private var held = false
  private var done = false

  def paused: Boolean = held
  def speed: Int = fast

  /** The replay was played to its end. */
  def finished: Boolean = done

  /** Why the replay cannot be played, if so: other levels, or a file that is not right. */
  def problem: Option[String] = screen.view.problem

  def pause(): Unit =
    held = !held
    say()

  /** @param times
    *   how many frames of the match per frame of time
    */
  def speed(times: Int): Unit =
    fast = math.max(1, math.min(times, ReplayGame.MaxSpeed))
    canvas.muted = fast > 1
    say()

  private def say(): Unit =
    status.textContent = problem match
      case Some(why) => s"This replay cannot be played: $why"
      case None      =>
        val level = screen.view.game.fold("")(g => s": ${g.level.name}")
        val pace = if held then ", pause" else if fast > 1 then s", $fast times faster" else ""
        if done then "The replay is over" else s"Replay$level$pace"

  private def step(): Unit =
    if !held && problem.isEmpty then
      var times = fast
      while times > 0 && problem.isEmpty do
        times -= 1
        player.next().foreach(message => canvas.handle(screen.receive(message)))
        canvas.handle(screen.tick())
      val over = player.finished
      if over != done || problem.nonEmpty then
        done = over
        onChange()
      say()

  /** For tests in the browser. */
  private def debug(): js.Any =
    val game = screen.view.game
    js.Dynamic.literal(
      replay = true,
      stage = screen.stage.toString,
      problem = problem.getOrElse(""),
      level = screen.view.levelIndex,
      gameTime = game.fold(0)(_.gameTime),
      speed = fast,
      paused = held,
      finished = done,
      names = js.Array(replay.setup.names*)
    )

  locally {
    keys.reset()
    keys.onCommand = {
      case "pause" => pause()
      case _       => ()
    }
    dom.window.asInstanceOf[js.Dynamic].xblastDebug = (() => debug()): js.Function0[js.Any]
    say()
    canvas.start(() => step())
  }

  /** Nothing more is drawn or played. */
  def stop(): Unit = canvas.stop()

object ReplayGame:
  val Speeds: Vector[Int] = Vector(1, 2, 4, 8)
  val MaxSpeed = 8
