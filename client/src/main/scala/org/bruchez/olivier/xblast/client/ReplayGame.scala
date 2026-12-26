package org.bruchez.olivier.xblast.client

import scala.scalajs.js

import org.scalajs.dom

import org.bruchez.olivier.xblast.protocol.{LevelFile, MatchScreen, Replay, ReplayPlayer}

/** A match that is played again from its replay, with a pause and a speed.
  *
  * @param levels
  *   the level files of this client, by name
  * @param onChange
  *   called when the replay comes to another level, and when it stops by itself (its end, or
  *   something wrong with it)
  * @param from
  *   the level of the match to start at, from 0
  * @param times
  *   the speed to start with
  */
final class ReplayGame(
    stage: Stage,
    levels: String => Option[LevelFile],
    val replay: Replay,
    onChange: () => Unit,
    from: Int = 0,
    times: Int = 1
):
  import stage.{keys, status}

  private val screen = new MatchScreen(levels, (js.Math.random() * 0x7fffffff).toInt)
  private val canvas = new MatchCanvas(stage, screen)
  private val player = new ReplayPlayer(replay)
  stage.mode("Replay")
  private var fast = 1
  private var held = false
  private var done = false
  private var shown = -1

  /** The level that is on the screen, from 0. */
  def level: Int = math.max(0, screen.view.levelIndex)

  /** How many levels the match has. */
  def levelCount: Int = replay.levels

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
      if over != done || problem.nonEmpty || level != shown then
        done = over
        shown = level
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
      levels = levelCount,
      gameTime = game.fold(0)(_.gameTime),
      victories = js.Array(game.fold(Seq.empty)(_.players.toSeq.map(_.victories))*),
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
    // the levels before the one to start at are played at once, without their pictures and
    // sounds
    player.skipTo(from).foreach(screen.receive)
    shown = level
    speed(times)
    canvas.start(() => step())
  }

  /** Nothing more is drawn or played. */
  def stop(): Unit = canvas.stop()

object ReplayGame:
  val Speeds: Vector[Int] = Vector(1, 2, 4, 8)
  val MaxSpeed = 8
