package org.bruchez.olivier.xblast.protocol

import org.bruchez.olivier.xblast.sim.{GameSetup, LevelConfig, LevelEdit}

object Protocol:
  /** The version of the messages: a server and a client must have the same. */
  val Version = 3

  val MaxPlayers = 6
  val MaxName = 16
  val MaxLevelName = 64

  /** the name, in a match, of the level that the room got from one of its players */
  val OwnLevel = "+"

  /** the largest text of a level, in bytes */
  val MaxLevelText: Int = LevelEdit.MaxBytes
  val MaxReason = 120

  /** why the server refuses somebody whose name is the name of somebody who is connected */
  val NameTaken = "somebody has this name already"

  /** the people in one room who only watch */
  val MaxWatchers = 20

  /** the letters of the code of a room: none that looks like another */
  val CodeLetters = "ABCDEFGHJKLMNPQRSTUVWXYZ23456789"
  val CodeLength = 6

  /** A name: 1 to 16 letters of western languages, digits, spaces and a few signs; no space at an
    * end, and no two spaces in a row. Nothing that means something in a web page.
    */
  def validName(name: String): Boolean =
    name.nonEmpty && name.length <= MaxName &&
      name.head != ' ' && name.last != ' ' && !name.contains("  ") &&
      name.forall { c =>
        (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9') ||
        " _.-".indexOf(c) >= 0 || (c >= 0xc0 && c <= 0xff && c != 0xd7 && c != 0xf7)
      }

  def validCode(code: String): Boolean =
    code.length == CodeLength && code.forall(CodeLetters.indexOf(_) >= 0)

  /** the name of a replay on the server: 10 of the letters of the codes */
  val ReplayIdLength = 10

  def validReplayId(id: String): Boolean =
    id.length == ReplayIdLength && id.forall(CodeLetters.indexOf(_) >= 0)

  /** the shortest and the longest password, in characters */
  val MinPassword = 8
  val MaxPassword = 64

  /** the lines of a ranking list in one message */
  val MaxStandings = 50

  /** the games of the history of a player in one message */
  val MaxGames = 20

  /** the games before a ranking is official */
  val OfficialGames = 10

  /** the largest message of a client, and of the server, in bytes */
  val MaxClientMessage: Int = MaxLevelText + 64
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
      names.forall(Protocol.validName) &&
      lives >= 1 && lives <= 9 && wins >= 1 && wins <= 9

  def gameSetup: GameSetup = GameSetup(teams, lives, useRecLives = recLives, names = names)

/** What the first player of a room decides.
  *
  * @param bots
  *   how many bots join the players, as far as there is room for them
  * @param teams
  *   0 for no teams, or 2 or 3 teams: the players go to them in turn
  */
final case class RoomSettings(bots: Int, lives: Int, wins: Int, teams: Int):
  def valid: Boolean =
    bots >= 0 && bots < Protocol.MaxPlayers && lives >= 1 && lives <= 9 &&
      wins >= 1 && wins <= 9 && (teams == 0 || teams == 2 || teams == 3)

object RoomSettings:
  val Default: RoomSettings = RoomSettings(bots = 2, lives = 3, wins = 3, teams = 0)

/** One line of the ranking list.
  *
  * @param points
  *   the ranking, in points: a new player has 1000
  * @param games
  *   the games that counted for this player
  */
final case class Standing(name: String, points: Int, games: Int):
  def official: Boolean = games >= Protocol.OfficialGames

/** A game in the history of a player.
  *
  * @param ended
  *   seconds since 1970
  * @param replay
  *   the name of the replay of the game, if the server kept one
  * @param wins
  *   the levels that the player won
  * @param score
  *   the points that the player got from the game
  * @param after
  *   the ranking after the game, in points
  */
final case class PlayedGame(ended: Long, replay: Option[String], wins: Int, score: Int, after: Int)

/** The ranking of a player before and after a game, in points. */
final case class RankChange(name: String, before: Int, after: Int)

/** A room, as the people outside see it. */
final case class RoomSummary(code: String, players: Vector[String], playing: Boolean)

/** A level file that the server and the clients both have. The server names the level and gives the
  * hash of its text: a client with another text must not play.
  */
final class LevelFile(val name: String, val text: String):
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
  /** First message: the versions that the client speaks, and the name of the player.
    *
    * @param token
    *   0, or the token of an earlier `Welcome`: a client whose connection was lost takes its place
    *   again, in its room and in its match
    */
  case Hello(protocol: Int, rules: Int, name: String, token: Long = 0)

  /** First message, in the place of `Hello`, for a player with an account: the games count for the
    * ranking.
    *
    * @param create
    *   the account does not exist yet: the server makes it
    */
  case Login(protocol: Int, rules: Int, name: String, password: String, create: Boolean)

  /** asks for the ranking list: `Standings` */
  case AskStandings

  /** asks for the last games of a player with an account: `Games` */
  case AskGames(name: String)

  /** A player with an account takes another password: `PasswordChanged`, or `Failed`. */
  case ChangePassword(old: String, fresh: String)

  /** The first player of a room gives a level for its matches: the text of a level file, one byte
    * per character. An empty text: the levels of the game again.
    */
  case SetLevel(text: String)

  /** the client lost its way in the match: the server sends the match again */
  case Resync

  /** opens a new room and goes in */
  case Create

  /** goes into the room with this code */
  case Enter(code: String)

  /** goes out of the room, back to the lobby */
  case Leave

  /** the first player of the room changes its settings */
  case Configure(settings: RoomSettings)

  /** the first player of the room starts a match */
  case Start

  /** A key of the player: the action byte of `Game.step`. Before a level, a bomb means "ready". */
  case Input(action: Int)

  /** answered by `Pong` with the same number: to measure the delay */
  case Ping(time: Int)

/** What the server sends. One connection gets its messages in the order in which they were sent.
  */
enum ServerMessage:
  /** @param token
    *   a secret of this client: see `ClientMessage.Hello`
    */
  case Welcome(protocol: Int, rules: Int, token: Long)

  /** after `Welcome`, for a player with an account: the name as the account has it, and the ranking
    */
  case Signed(standing: Standing)

  /** the ranking list: the official rankings first, the best first */
  case Standings(list: Vector[Standing])

  /** the account of the client has the password that it asked for */
  case PasswordChanged

  /** The room plays a level that one of its players gave, with this name; or the levels of the game
    * again, if the name is empty.
    */
  case RoomLevel(name: String)

  /** The text of a level that the clients do not have, for the match that just started. It comes
    * before the first `LevelStart`, which names it.
    */
  case LevelText(name: String, text: String)

  /** the last games of a player that counted for the ranking, the latest first */
  case Games(name: String, games: Vector[PlayedGame])

  /** the match that just ended counted for the ranking of these players */
  case Ranked(changes: Vector[RankChange])

  /** the server does not want this client: wrong version, full, and so on */
  case Refused(reason: String)

  /** something that the client asked for was not done; the connection stays */
  case Failed(reason: String)

  /** For the people who are in no room: who is here, and the rooms. */
  case LobbyState(online: Vector[String], rooms: Vector[RoomSummary])

  /** For the people in a room. The first player decides.
    *
    * @param playing
    *   a match is on: `MatchStart` and the messages of the match follow
    */
  case RoomState(
      code: String,
      players: Vector[String],
      watchers: Vector[String],
      settings: RoomSettings,
      playing: Boolean
  )

  /** For the people in a room: the members whose connection is lost now. Their place is kept for a
    * short time, so they can come back; then they are out of the room.
    */
  case Away(names: Vector[String])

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

  /** the match that just ended can be watched again: the server keeps it under this name */
  case ReplaySaved(id: String)

  case Pong(time: Int)
