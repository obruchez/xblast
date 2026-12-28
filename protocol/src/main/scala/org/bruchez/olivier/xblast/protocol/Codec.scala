package org.bruchez.olivier.xblast.protocol

import java.io.ByteArrayOutputStream
import java.nio.charset.StandardCharsets.UTF_8
import scala.util.control.NoStackTrace

/** The messages as bytes. One message per WebSocket frame: a tag, then the fields; numbers with the
  * high byte first.
  *
  * The bytes come from the network: the decoders accept exactly what the encoders write, and say
  * what is wrong with anything else. They never throw, and never make something large out of a
  * small message.
  */
object Codec:

  private final class Malformed(message: String) extends RuntimeException(message) with NoStackTrace

  private def bad(message: String): Nothing = throw new Malformed(message)

  private final class Writer:
    private val out = new ByteArrayOutputStream
    def u8(v: Int): Unit = out.write(v & 0xff)
    def i32(v: Int): Unit =
      u8(v >>> 24)
      u8(v >>> 16)
      u8(v >>> 8)
      u8(v)
    def i64(v: Long): Unit =
      i32((v >>> 32).toInt)
      i32(v.toInt)
    def string(s: String): Unit =
      val bytes = s.getBytes(UTF_8)
      require(bytes.length <= 255, "text too long for a message")
      u8(bytes.length)
      out.write(bytes, 0, bytes.length)

    /** a long text with one byte per character, like a level file */
    def text(s: String): Unit =
      require(s.length <= Protocol.MaxLevelText, "text too long for a message")
      require(s.forall(_ <= 0xff), "not a text of bytes")
      i32(s.length)
      for c <- s do u8(c)
    def result: Array[Byte] = out.toByteArray

  private final class Reader(bytes: Array[Byte]):
    private var at = 0
    def left: Int = bytes.length - at
    def u8(): Int =
      if at >= bytes.length then bad("message too short")
      at += 1
      bytes(at - 1) & 0xff
    def i32(): Int = (u8() << 24) | (u8() << 16) | (u8() << 8) | u8()
    def i64(): Long = (i32().toLong << 32) | (i32().toLong & 0xffffffffL)
    def text(): String =
      val length = i32()
      if length < 0 || length > Protocol.MaxLevelText then bad("text too long")
      if length > left then bad("message too short")
      val s = new String(Array.tabulate(length)(i => (bytes(at + i) & 0xff).toChar))
      at += length
      s
    def string(maxChars: Int): String =
      val length = u8()
      if length > left then bad("message too short")
      val s = new String(bytes, at, length, UTF_8)
      // bytes that are not a text are not replaced by something else: they are refused
      if !java.util.Arrays.equals(s.getBytes(UTF_8), bytes.slice(at, at + length)) then
        bad("not a text")
      at += length
      if s.length > maxChars then bad("text too long")
      s
    def end(): Unit = if left != 0 then bad("message too long")

  private def decode[A](bytes: Array[Byte], max: Int)(read: Reader => A): Either[String, A] =
    if bytes.length > max then Left("message too large")
    else
      try
        val reader = new Reader(bytes)
        val message = read(reader)
        reader.end()
        Right(message)
      catch case e: Malformed => Left(e.getMessage)

  // ---- client messages ----

  def encode(message: ClientMessage): Array[Byte] =
    val w = new Writer
    message match
      case ClientMessage.Hello(protocol, rules, name, token) =>
        w.u8(1)
        w.i32(protocol)
        w.i32(rules)
        w.string(name)
        w.i64(token)
      case ClientMessage.Input(action) =>
        w.u8(2)
        w.u8(action)
      case ClientMessage.Ping(time) =>
        w.u8(3)
        w.i32(time)
      case ClientMessage.Create =>
        w.u8(4)
      case ClientMessage.Enter(code) =>
        w.u8(5)
        w.string(code)
      case ClientMessage.Leave =>
        w.u8(6)
      case ClientMessage.Configure(settings) =>
        w.u8(7)
        writeSettings(w, settings)
      case ClientMessage.Start =>
        w.u8(8)
      case ClientMessage.Resync =>
        w.u8(9)
      case ClientMessage.Login(protocol, rules, name, password, create) =>
        w.u8(10)
        w.i32(protocol)
        w.i32(rules)
        w.string(name)
        w.string(password)
        w.u8(if create then 1 else 0)
      case ClientMessage.AskStandings =>
        w.u8(11)
      case ClientMessage.AskGames(name) =>
        w.u8(12)
        w.string(name)
      case ClientMessage.SetLevel(text) =>
        w.u8(13)
        w.text(text)
      case ClientMessage.ChangePassword(old, fresh) =>
        w.u8(14)
        w.string(old)
        w.string(fresh)
    w.result

  def decodeClient(bytes: Array[Byte]): Either[String, ClientMessage] =
    decode(bytes, Protocol.MaxClientMessage) { r =>
      r.u8() match
        case 1  => ClientMessage.Hello(r.i32(), r.i32(), name(r), r.i64())
        case 2  => ClientMessage.Input(r.u8())
        case 3  => ClientMessage.Ping(r.i32())
        case 4  => ClientMessage.Create
        case 5  => ClientMessage.Enter(code(r))
        case 6  => ClientMessage.Leave
        case 7  => ClientMessage.Configure(readSettings(r))
        case 8  => ClientMessage.Start
        case 9  => ClientMessage.Resync
        case 10 =>
          ClientMessage.Login(r.i32(), r.i32(), name(r), r.string(Protocol.MaxPassword), flag(r))
        case 11 => ClientMessage.AskStandings
        case 12 => ClientMessage.AskGames(name(r))
        case 13 => ClientMessage.SetLevel(r.text())
        case 14 =>
          ClientMessage.ChangePassword(
            r.string(Protocol.MaxPassword),
            r.string(Protocol.MaxPassword)
          )
        case _ => bad("unknown message")
    }

  private def name(r: Reader): String =
    val s = r.string(Protocol.MaxName)
    if !Protocol.validName(s) then bad("wrong name")
    s

  private def code(r: Reader): String =
    val s = r.string(Protocol.CodeLength)
    if !Protocol.validCode(s) then bad("wrong code")
    s

  private def writeNames(w: Writer, names: Vector[String]): Unit =
    require(names.length <= 255, "too many names for a message")
    w.u8(names.length)
    names.foreach(w.string)

  private def readNames(r: Reader, max: Int): Vector[String] =
    val count = r.u8()
    if count > max then bad("too many names")
    Vector.fill(count)(name(r))

  private def writeSettings(w: Writer, s: RoomSettings): Unit =
    w.u8(s.bots)
    w.u8(s.lives)
    w.u8(s.wins)
    w.u8(s.teams)

  private def readSettings(r: Reader): RoomSettings =
    val settings = RoomSettings(r.u8(), r.u8(), r.u8(), r.u8())
    if !settings.valid then bad("wrong settings")
    settings

  // ---- server messages ----

  // points and games are never negative, and never very large
  private def count(r: Reader): Int =
    val v = r.i32()
    if v < 0 then bad("wrong number")
    v

  private def writeStanding(w: Writer, s: Standing): Unit =
    w.string(s.name)
    w.i32(s.points)
    w.i32(s.games)

  private def readStanding(r: Reader): Standing = Standing(name(r), count(r), count(r))

  private def writeSetup(w: Writer, s: MatchSetup): Unit =
    w.u8(s.players)
    for p <- 0 until s.players do
      w.string(s.names(p))
      w.u8(s.teams(p))
      w.u8(if s.bots(p) then 1 else 0)
    w.u8(s.lives)
    w.u8(s.wins)
    w.u8(if s.recLives then 1 else 0)

  private def flag(r: Reader): Boolean = r.u8() match
    case 0 => false
    case 1 => true
    case _ => bad("not a yes or a no")

  private def readSetup(r: Reader): MatchSetup =
    val players = r.u8()
    if players < 2 || players > Protocol.MaxPlayers then bad("wrong number of players")
    val all = Vector.fill(players)((name(r), r.u8(), flag(r)))
    val setup = MatchSetup(all.map(_._1), all.map(_._2), all.map(_._3), r.u8(), r.u8(), flag(r))
    if !setup.valid then bad("wrong match")
    setup

  def encode(message: ServerMessage): Array[Byte] =
    val w = new Writer
    message match
      case ServerMessage.Welcome(protocol, rules, token) =>
        w.u8(1)
        w.i32(protocol)
        w.i32(rules)
        w.i64(token)
      case ServerMessage.Refused(reason) =>
        w.u8(2)
        w.string(reason)
      case ServerMessage.MatchStart(setup, you) =>
        w.u8(3)
        writeSetup(w, setup)
        w.u8(you)
      case ServerMessage.Dropped(player) =>
        w.u8(4)
        w.u8(player)
      case ServerMessage.LevelStart(index, level, levelHash, seed) =>
        w.u8(5)
        w.i32(index)
        w.string(level)
        w.i64(levelHash)
        w.i32(seed)
      case ServerMessage.Frames(first, actions) =>
        w.u8(6)
        w.i32(first)
        w.i32(actions.length)
        actions.foreach(w.u8)
      case ServerMessage.Check(time, hash) =>
        w.u8(7)
        w.i32(time)
        w.i64(hash)
      case ServerMessage.LevelEnd(lastTeam) =>
        w.u8(8)
        w.u8(lastTeam)
      case ServerMessage.MatchEnd =>
        w.u8(9)
      case ServerMessage.Pong(time) =>
        w.u8(10)
        w.i32(time)
      case ServerMessage.Failed(reason) =>
        w.u8(11)
        w.string(reason)
      case ServerMessage.LobbyState(online, rooms) =>
        w.u8(12)
        writeNames(w, online)
        require(rooms.length <= 255, "too many rooms for a message")
        w.u8(rooms.length)
        for room <- rooms do
          w.string(room.code)
          writeNames(w, room.players)
          w.u8(if room.playing then 1 else 0)
      case ServerMessage.ReplaySaved(id) =>
        w.u8(14)
        w.string(id)
      case ServerMessage.Signed(standing) =>
        w.u8(15)
        writeStanding(w, standing)
      case ServerMessage.Standings(list) =>
        require(list.length <= Protocol.MaxStandings, "too many lines for a message")
        w.u8(16)
        w.u8(list.length)
        list.foreach(writeStanding(w, _))
      case ServerMessage.PasswordChanged =>
        w.u8(21)
      case ServerMessage.Away(names) =>
        w.u8(22)
        writeNames(w, names)
      case ServerMessage.RoomLevel(name) =>
        w.u8(19)
        w.string(name)
      case ServerMessage.LevelText(name, text) =>
        w.u8(20)
        w.string(name)
        w.text(text)
      case ServerMessage.Games(name, games) =>
        require(games.length <= Protocol.MaxGames, "too many games for a message")
        w.u8(18)
        w.string(name)
        w.u8(games.length)
        for game <- games do
          w.i64(game.ended)
          w.string(game.replay.getOrElse(""))
          w.u8(game.wins)
          w.i32(game.score)
          w.i32(game.after)
      case ServerMessage.Ranked(changes) =>
        require(changes.length <= Protocol.MaxPlayers, "too many players for a message")
        w.u8(17)
        w.u8(changes.length)
        for change <- changes do
          w.string(change.name)
          w.i32(change.before)
          w.i32(change.after)
      case ServerMessage.RoomState(code, players, watchers, settings, playing) =>
        w.u8(13)
        w.string(code)
        writeNames(w, players)
        writeNames(w, watchers)
        writeSettings(w, settings)
        w.u8(if playing then 1 else 0)
    w.result

  def decodeServer(bytes: Array[Byte]): Either[String, ServerMessage] =
    decode(bytes, Protocol.MaxServerMessage) { r =>
      r.u8() match
        case 1 => ServerMessage.Welcome(r.i32(), r.i32(), r.i64())
        case 2 => ServerMessage.Refused(r.string(Protocol.MaxReason))
        case 3 =>
          val setup = readSetup(r)
          val you = r.u8()
          if you != 255 && you >= setup.players then bad("wrong player")
          ServerMessage.MatchStart(setup, if you == 255 then -1 else you)
        case 4 =>
          val player = r.u8()
          if player >= Protocol.MaxPlayers then bad("wrong player")
          ServerMessage.Dropped(player)
        case 5 =>
          val index = r.i32()
          if index < 0 then bad("wrong level number")
          ServerMessage.LevelStart(index, r.string(Protocol.MaxLevelName), r.i64(), r.i32())
        case 6 =>
          val first = r.i32()
          val count = r.i32()
          // the count must be the bytes that are really there: nothing is allocated before
          if first < 1 || count < 0 || count != r.left then bad("wrong frames")
          ServerMessage.Frames(first, Vector.fill(count)(r.u8()))
        case 7 =>
          val time = r.i32()
          if time < 0 then bad("wrong time")
          ServerMessage.Check(time, r.i64())
        case 8  => ServerMessage.LevelEnd(r.u8())
        case 9  => ServerMessage.MatchEnd
        case 10 => ServerMessage.Pong(r.i32())
        case 11 => ServerMessage.Failed(r.string(Protocol.MaxReason))
        case 12 =>
          val online = readNames(r, 255)
          val rooms = Vector.fill(r.u8()) {
            RoomSummary(code(r), readNames(r, Protocol.MaxPlayers), flag(r))
          }
          ServerMessage.LobbyState(online, rooms)
        case 14 =>
          val id = r.string(Protocol.ReplayIdLength)
          if !Protocol.validReplayId(id) then bad("wrong replay")
          ServerMessage.ReplaySaved(id)
        case 15 => ServerMessage.Signed(readStanding(r))
        case 16 =>
          val lines = r.u8()
          if lines > Protocol.MaxStandings then bad("too many lines")
          ServerMessage.Standings(Vector.fill(lines)(readStanding(r)))
        case 19 => ServerMessage.RoomLevel(r.string(Protocol.MaxLevelName))
        case 21 => ServerMessage.PasswordChanged
        case 22 => ServerMessage.Away(readNames(r, Protocol.MaxPlayers + Protocol.MaxWatchers))
        case 20 => ServerMessage.LevelText(r.string(Protocol.MaxLevelName), r.text())
        case 18 =>
          val player = name(r)
          val games = r.u8()
          if games > Protocol.MaxGames then bad("too many games")
          ServerMessage.Games(
            player,
            Vector.fill(games) {
              val ended = r.i64()
              if ended < 0 then bad("wrong time")
              val replay = r.string(Protocol.ReplayIdLength)
              if replay.nonEmpty && !Protocol.validReplayId(replay) then bad("wrong replay")
              PlayedGame(ended, Option.when(replay.nonEmpty)(replay), r.u8(), count(r), count(r))
            }
          )
        case 17 =>
          val players = r.u8()
          if players > Protocol.MaxPlayers then bad("too many players")
          ServerMessage.Ranked(Vector.fill(players)(RankChange(name(r), count(r), count(r))))
        case 13 =>
          ServerMessage.RoomState(
            code(r),
            readNames(r, Protocol.MaxPlayers),
            readNames(r, Protocol.MaxWatchers),
            readSettings(r),
            flag(r)
          )
        case _ => bad("unknown message")
    }
