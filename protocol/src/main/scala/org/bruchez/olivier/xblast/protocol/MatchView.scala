package org.bruchez.olivier.xblast.protocol

import org.bruchez.olivier.xblast.sim.{Game, PlayerConst}

/** A match on the side of a client: the same game as on the server, played from the keys that the
  * server confirms (see `MatchHost`).
  *
  * The view trusts nothing that it cannot check: a level that it does not have, a frame that does
  * not follow the last one, or a state that differs from the state of the server stop it
  * (`problem`). The client then asks the server for the history of the match and starts again with
  * a new view.
  *
  * @param levels
  *   the level files of this client, by name
  */
final class MatchView(levels: String => Option[LevelFile]):
  import ServerMessage.*

  private var matchSetup: Option[MatchSetup] = None
  private var me = -1
  private var current: Option[Game] = None
  private var index = -1
  private var state = MatchPhase.Idle
  private var winner = PlayerConst.TeamNoWinner
  private var trouble: Option[String] = None
  private var answer: Option[Int] = None
  // the levels that came with the match
  private var own = Map.empty[String, LevelFile]

  def setup: Option[MatchSetup] = matchSetup

  /** The player of this client, or -1. */
  def you: Int = me

  def game: Option[Game] = current
  def levelIndex: Int = index
  def phase: MatchPhase = state

  /** The team that won the level played last. */
  def lastTeam: Int = winner

  /** Why the view stopped, if it did: it ignores the messages from then on. */
  def problem: Option[String] = trouble

  /** The number of the last `Pong`, once. */
  def pong(): Option[Int] =
    val time = answer
    answer = None
    time

  private def stop(why: String): Unit = if trouble.isEmpty then trouble = Some(why)

  private def levelStart(m: LevelStart): Unit =
    val setup = matchSetup
    if setup.isEmpty then stop("a level before the match")
    else if m.index != index + 1 then stop(s"level ${m.index} after level $index")
    else if state == MatchPhase.Intro || state == MatchPhase.Playing then
      stop("a level before the end of the last one")
    else
      own.get(m.level).orElse(levels(m.level)) match
        case None       => stop(s"no level ${m.level}")
        case Some(file) =>
          if file.hash != m.levelHash then stop(s"another text for the level ${m.level}")
          else
            file.config match
              case Left(error)  => stop(s"level ${m.level}: $error")
              case Right(level) =>
                val next = current match
                  case None           => new Game(level, setup.get.gameSetup, m.seed)
                  case Some(previous) => previous.next(level, m.seed)
                next.levelIntro()
                current = Some(next)
                index = m.index
                state = MatchPhase.Intro

  private def frames(m: Frames): Unit =
    val players = matchSetup.fold(0)(_.players)
    current match
      case Some(game) if state == MatchPhase.Intro || state == MatchPhase.Playing =>
        if m.first != game.gameTime + 1 then stop(s"frame ${m.first} after frame ${game.gameTime}")
        else if players == 0 || m.actions.length % players != 0 then stop("half a frame")
        else
          state = MatchPhase.Playing
          val all = m.actions.grouped(players)
          // nothing is played after the end of the level
          while trouble.isEmpty && all.hasNext do
            if game.finished then stop("a frame after the end of the level")
            else game.step(all.next())
      case _ => stop("a frame outside a level")

  private def levelEnd(m: LevelEnd): Unit =
    current match
      case Some(game) if state == MatchPhase.Playing && game.finished =>
        game.result()
        winner = game.storeResult()
        if winner != m.lastTeam then stop(s"the team $winner wins here, ${m.lastTeam} there")
        else
          game.levelEnd(winner)
          state = MatchPhase.Ended
      case _ => stop("the end of a level that is not over")

  /** Takes one message of the server. The messages must come in the order of the server. */
  def receive(message: ServerMessage): Unit =
    if trouble.isEmpty then
      message match
        case MatchStart(setup, you) =>
          if matchSetup.nonEmpty then stop("a match in a match")
          else if !setup.valid then stop("wrong match")
          else
            matchSetup = Some(setup)
            me = you
        case LevelText(name, text) =>
          if matchSetup.isEmpty then stop("the text of a level before the match")
          else if index >= 0 then stop("the text of a level after the first level")
          else if own.size >= MatchView.MaxTexts then stop("too many texts of levels")
          else own += name -> new LevelFile(name, text)
        case m: LevelStart     => levelStart(m)
        case m: Frames         => frames(m)
        case Check(time, hash) =>
          current match
            case Some(game) if game.gameTime == time =>
              if game.state.hash != hash then stop(s"another state at the frame $time")
            case _ => stop(s"a check for the frame $time at another time")
        case m: LevelEnd     => levelEnd(m)
        case Dropped(player) =>
          current match
            case Some(game) if state == MatchPhase.Ended && player < game.players.length =>
              game.drop(player)
            case _ => stop("a player leaves in the middle of a level")
        case MatchEnd =>
          if state == MatchPhase.Ended then state = MatchPhase.Over
          else stop("the end of the match in the middle of a level")
        case Pong(time)      => answer = Some(time)
        case Refused(reason) => stop(s"refused: $reason")
        // not about the match
        case _: Welcome | _: Failed | _: LobbyState | _: RoomState | _: ReplaySaved | _: Away           => ()
        case _: Signed | _: Standings | _: Ranked | _: Games | _: RoomLevel | PasswordChanged => ()

object MatchView:
  /** the texts of levels that can come with a match */
  val MaxTexts = 4
