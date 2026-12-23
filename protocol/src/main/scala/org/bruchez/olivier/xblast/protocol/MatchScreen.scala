package org.bruchez.olivier.xblast.protocol

import org.bruchez.olivier.xblast.sim.{BlockPicture, Display, ScoreBoard}

/** Something for the client to do, besides drawing the display. */
enum ScreenEvent:
  /** the pictures of the blocks changed: those of a level, or of the score board */
  case Blocks(pictures: Vector[BlockPicture])

  /** the sounds of the display are to be played now */
  case Sounds

  /** all the sounds stop */
  case Silence

/** What a client shows of a match: the game of the `MatchView`, and between two levels what the
  * original shows there: the winners who jump, the score board, and at the end the winner of the
  * match.
  *
  * The server says when a level starts and ends; what is between is only on the screen, and runs
  * with the clock of the client (`tick`). None of it changes how the next level is played.
  *
  * @param levels
  *   the level files of this client, by name
  * @param boardSeed
  *   any number: for the audience of the score board
  */
final class MatchScreen(levels: String => Option[LevelFile], boardSeed: Int):
  import MatchScreen.*
  import ScreenEvent.*
  import ServerMessage.*

  val view = new MatchView(levels)

  private var board: Option[ScoreBoard] = None
  private var current = Stage.Idle
  private var ticks = 0

  def stage: Stage = current

  /** What to draw, once the first level is known. */
  def display: Option[Display] = view.game.map(_.display)

  /** The score board comes: over the level, or over the winners who still jump. */
  private def showBoard(winner: Boolean): Vector[ScreenEvent] =
    (for game <- view.game; b <- board yield
      if winner then b.showWinner(game, view.lastTeam) else b.show(game, view.lastTeam)
      current = if winner then Stage.Winner else Stage.Scores
      Vector(Silence, Blocks(ScoreBoard.Pictures), Sounds)
    ).getOrElse(Vector.empty)

  /** Takes one message of the server, in the order of the server. */
  def receive(message: ServerMessage): Vector[ScreenEvent] =
    if view.problem.nonEmpty then Vector.empty
    else
      message match
        case MatchStart(setup, _) =>
          view.receive(message)
          if view.problem.isEmpty then
            board = Some(new ScoreBoard(setup.players, setup.wins, boardSeed))
          Vector.empty
        case _: LevelStart =>
          // the score board goes away before the next level is made, like in the local game
          if current == Stage.Scores then board.foreach(_.hide())
          view.receive(message)
          view.game match
            case Some(game) if view.problem.isEmpty =>
              current = Stage.Intro
              Vector(Silence, Blocks(game.level.blocks))
            case _ => Vector.empty
        case Frames(_, actions) =>
          view.receive(message)
          if view.problem.isEmpty then
            current = Stage.Playing
            // many frames at once: somebody who comes late does not hear the past
            if actions.length == view.setup.fold(0)(_.players) then Vector(Sounds)
            else Vector.empty
          else Vector.empty
        case _: LevelEnd =>
          view.receive(message)
          if view.problem.isEmpty then
            current = Stage.Jump
            ticks = 0
            Vector(Sounds)
          else Vector.empty
        case MatchEnd =>
          view.receive(message)
          if view.problem.isEmpty then showBoard(winner = true) else Vector.empty
        case _ =>
          view.receive(message)
          Vector.empty

  /** One frame of the time of the client: 50 milliseconds. */
  def tick(): Vector[ScreenEvent] =
    if view.problem.nonEmpty then Vector.empty
    else
      current match
        case Stage.Jump =>
          view.game.foreach(_.animateWinner())
          ticks += 1
          if ticks >= MatchHost.EndFrames then showBoard(winner = false) else Vector.empty
        case Stage.Scores | Stage.Winner =>
          board.foreach(_.animate())
          Vector.empty
        case _ => Vector.empty

object MatchScreen:
  enum Stage:
    /** before the first level */
    case Idle

    /** the level is shown, the players get ready */
    case Intro

    case Playing

    /** the level is over: the winners jump */
    case Jump

    /** the score board between two levels */
    case Scores

    /** the winner of the match */
    case Winner
