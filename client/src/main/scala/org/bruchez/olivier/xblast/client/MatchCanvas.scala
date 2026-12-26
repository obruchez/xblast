package org.bruchez.olivier.xblast.client

import scala.scalajs.js

import org.scalajs.dom

import org.bruchez.olivier.xblast.media.PlayerLook
import org.bruchez.olivier.xblast.protocol.{MatchScreen, ScreenEvent}
import org.bruchez.olivier.xblast.sim.ScoreBoard

/** Draws what a `MatchScreen` shows on the canvas of the page, and plays its sounds: for a match on
  * a server, and for a replay.
  */
final class MatchCanvas(stage: Stage, screen: MatchScreen):
  import stage.{audio, frame, painter}

  /** no sound: for a replay that goes faster than the match */
  var muted = false

  private var stopped = false
  private var last = js.Date.now()

  // everybody has the look of the original for now
  painter.players(Vector.tabulate(ScoreBoard.DefaultPlayers)(PlayerLook.defaults))

  /** What the screen asks for, besides drawing. */
  def handle(events: Vector[ScreenEvent]): Unit =
    events.foreach {
      case ScreenEvent.Blocks(pictures) => painter.level(pictures)
      case ScreenEvent.Sounds  => if !muted then screen.display.foreach(d => audio.play(d.sounds))
      case ScreenEvent.Silence => audio.stopAll()
    }

  private def tick(step: () => Unit): Unit =
    if !stopped then
      val now = js.Date.now()
      // the frames that are due, a few at most: a tab that was hidden does not catch up
      var due = math.min(((now - last) / LocalGame.FrameMillis).toInt, 4)
      if due > 0 then
        last = if due == 4 then now else last + due * LocalGame.FrameMillis
        while due > 0 do
          step()
          due -= 1
      // always draw what is there: the frames of a server come when they come
      screen.display.foreach { display =>
        painter.paint(display, frame)
        val level =
          screen.view.game.map(_.level).filter(_ => screen.stage == MatchScreen.Stage.Intro)
        stage.screen.show(
          frame,
          painter.texts(display),
          level.fold(Vector.empty)(LevelTexts.banner),
          level.fold(Vector.empty)(LevelTexts.boxes)
        )
      }
      dom.window.requestAnimationFrame(_ => tick(step))

  /** Starts to draw.
    *
    * @param step
    *   called for each frame of time, 20 times per second
    */
  def start(step: () => Unit): Unit = tick(step)

  /** Nothing more is drawn or played. */
  def stop(): Unit =
    stopped = true
    // the last picture stays on the screen: the label must not say that a match is on
    stage.mode("Nothing is played now")
    audio.stopAll()
