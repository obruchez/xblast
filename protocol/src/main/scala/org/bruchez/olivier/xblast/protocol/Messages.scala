package org.bruchez.olivier.xblast.protocol

import org.bruchez.olivier.xblast.sim.{GameSetup, LevelConfig}

object Protocol:
  /** The version of the messages: a server and a client must have the same. */
  val Version = 1

  val MaxPlayers = 6
  val MaxName = 16
  val MaxLevelName = 64
  val MaxReason = 120

  /** the largest message of a client, and of the server, in bytes */
  val MaxClientMessage = 64
  val MaxServerMessage: Int = 4 << 20

/** A match: a game of several levels with the same players, until one has enough victories.
  *
  * @param teams
  *   for each player: 0 for no team, or the team from 1 to 3
  * @param bots
  *   the players that the server plays
  */
final case class MatchSetup(
    names: Vector[String],
    teams: Vector[Int],
    bots: Vector[Boolean],
    lives: Int,
    wins: Int,
    recLives: Boolean = false
):
  def players: Int = names.length

  def valid: Boolean =
    players >= 2 && players <= Protocol.MaxPlayers &&
      teams.length == players && bots.length == players &&
      teams.forall(t => t >= 0 && t <= 3) &&
      names.forall(n => n.nonEmpty && n.length <= Protocol.MaxName) &&
      lives >= 1 && lives <= 9 && wins >= 1 && wins <= 9

  def gameSetup: GameSetup = GameSetup(teams, lives, useRecLives = recLives, names = names)

/** A level file that the server and the clients both have. The server names the level and gives the
  * hash of its text: a client with another text must not play.
  */
final class LevelFile(val name: String, text: String):
  lazy val config: Either[String, LevelConfig] = LevelConfig.parse(text)

  /** FNV-1a 64 of the text, one byte per character */
  lazy val hash: Long =
    var h = 0xcbf29ce484222325L
    for c <- text do
      h ^= (c & 0xff).toLong
      h *= 0x100000001b3L
    h

/** Where a match is. */
enum MatchPhase:
  /** before the first level */
  case Idle

  /** the level is shown, the players get ready */
  case Intro

  /** the level is played */
  case Playing

  /** the level is over: the winners jump, then the score board */
  case Ended

  /** the match is over */
  case Over

/** What a client sends. */
enum ClientMessage:
  /** first message: the versions that the client speaks, and the name of the player */
  case Hello(protocol: Int, rules: Int, name: String)

  /** A key of the player: the action byte of `Game.step`. Before a level, a bomb means "ready". */
  case Input(action: Int)

  /** answered by `Pong` with the same number: to measure the delay */
  case Ping(time: Int)

/** What the server sends. One connection gets its messages in the order in which they were sent.
  */
enum ServerMessage:
  case Welcome(protocol: Int, rules: Int)

  /** the server does not want this client: wrong version, full, and so on */
  case Refused(reason: String)

  /** @param you
    *   the player of this client, or -1 for somebody who only watches
    */
  case MatchStart(setup: MatchSetup, you: Int)

  /** the player is out of the match from the next level on (the connection was lost) */
  case Dropped(player: Int)

  /** @param index
    *   0 for the first level of the match
    * @param levelHash
    *   see `LevelFile.hash`
    * @param seed
    *   of the random numbers of the level
    */
  case LevelStart(index: Int, level: String, levelHash: Long, seed: Int)

  /** The keys of all the players for one frame or more, as the server played them.
    *
    * @param first
    *   the time of the first of these frames (the first frame of a level has the time 1)
    * @param actions
    *   one byte per player and per frame
    */
  case Frames(first: Int, actions: Vector[Int])

  /** the hash of the state of the game after the frame of this time */
  case Check(time: Int, hash: Long)

  /** the level is over, and this team won it (or `PlayerConst.TeamNoWinner`) */
  case LevelEnd(lastTeam: Int)

  case MatchEnd

  case Pong(time: Int)
