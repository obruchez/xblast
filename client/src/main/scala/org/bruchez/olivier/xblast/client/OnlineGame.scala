package org.bruchez.olivier.xblast.client

import scala.scalajs.js

import org.scalajs.dom

import org.bruchez.olivier.xblast.media.PlayerLook
import org.bruchez.olivier.xblast.protocol.{
  ClientMessage,
  LevelFile,
  MatchScreen,
  ScreenEvent,
  ServerMessage
}
import org.bruchez.olivier.xblast.sim.ScoreBoard

/** A match on a server, on the screen of this client. The server decides everything: the client
  * sends its keys, and plays the same game from the keys that the server confirms.
  *
  * @param levels
  *   the level files of this client, by name
  * @param start
  *   the `MatchStart` message of the match
  * @param send
  *   sends a message to the server
  */
final class OnlineGame(
    stage: Stage,
    levels: String => Option[LevelFile],
    start: ServerMessage.MatchStart,
    send: ClientMessage => Unit
):
  import stage.{audio, frame, keys, painter, status}
  import MatchScreen.Stage as Phase

  private val screen = new MatchScreen(levels, (js.Math.random() * 0x7fffffff).toInt)
  private val watching = start.you < 0
  private var ready = false
  private var stopped = false
  private var last = js.Date.now()

  /** Why the game cannot go on, if so. */
  def problem: Option[String] = screen.view.problem

  private def handle(events: Vector[ScreenEvent]): Unit =
    events.foreach {
      case ScreenEvent.Blocks(pictures) => painter.level(pictures)
      case ScreenEvent.Sounds           => screen.display.foreach(d => audio.play(d.sounds))
      case ScreenEvent.Silence          => audio.stopAll()
    }

  private def say(): Unit =
    val bomb = keys.labels("bomb")
    status.textContent = problem match
      case Some(why) => s"The game stopped: $why"
      case None      =>
        screen.stage match
          case Phase.Intro if watching => "You watch this match"
          case Phase.Intro if ready    => "Waiting for the other players"
          case Phase.Intro             => s"$bomb when you are ready"
          case Phase.Playing           =>
            screen.view.game.fold("")(_.level.name) + (if watching then " (you watch)" else "")
          case Phase.Winner => "The match is over"
          case _            => ""

  /** A message of the server about the match. */
  def receive(message: ServerMessage): Unit =
    if !stopped then
      val before = screen.stage
      handle(screen.receive(message))
      if screen.stage == Phase.Intro && before != Phase.Intro then ready = false
      say()

  /** One frame of the time of this client: its keys go to the server. */
  private def step(): Unit =
    val mine = keys.action()
    if !watching && mine != 0 then
      screen.stage match
        case Phase.Intro =>
          if (mine & Keys.BombBit) != 0 && !ready then
            ready = true
            send(ClientMessage.Input(Keys.BombBit))
            say()
        case Phase.Playing => send(ClientMessage.Input(mine))
        case _             => ()
    handle(screen.tick())

  private def tick(): Unit =
    if !stopped then
      val now = js.Date.now()
      var due = math.min(((now - last) / LocalGame.FrameMillis).toInt, 4)
      if due > 0 then
        last = if due == 4 then now else last + due * LocalGame.FrameMillis
        while due > 0 do
          step()
          due -= 1
      // the frames of the server come when they come: always draw what is there
      screen.display.foreach { display =>
        painter.paint(display, frame)
        val level = screen.view.game.map(_.level).filter(_ => screen.stage == Phase.Intro)
        stage.screen.show(
          frame,
          painter.texts(display),
          level.fold(Vector.empty)(LevelTexts.banner),
          level.fold(Vector.empty)(LevelTexts.boxes)
        )
      }
      dom.window.requestAnimationFrame(_ => tick())

  /** For tests in the browser. */
  private def debug(): js.Any =
    val game = screen.view.game
    js.Dynamic.literal(
      online = true,
      stage = screen.stage.toString,
      problem = problem.getOrElse(""),
      you = start.you,
      level = screen.view.levelIndex,
      gameTime = game.fold(0)(_.gameTime),
      names = js.Array(start.setup.names*),
      audio = audio.state,
      sounds = audio.started,
      players = js.Array(game.fold(Seq.empty)(_.players.toSeq.map { p =>
        js.Dynamic.literal(x = p.x, y = p.y, lives = p.lives, victories = p.victories)
      })*)
    )

  locally {
    // everybody has the look of the original for now
    painter.players(Vector.tabulate(ScoreBoard.DefaultPlayers)(PlayerLook.defaults))
    keys.reset()
    keys.onCommand = _ => ()
    dom.window.asInstanceOf[js.Dynamic].xblastDebug = (() => debug()): js.Function0[js.Any]
    receive(start)
    tick()
  }

  /** The match is over for this client: nothing more is drawn or played. */
  def stop(): Unit =
    stopped = true
    audio.stopAll()
