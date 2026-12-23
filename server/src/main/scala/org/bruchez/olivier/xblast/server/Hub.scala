package org.bruchez.olivier.xblast.server

import scala.collection.mutable

import org.bruchez.olivier.xblast.protocol.*
import org.bruchez.olivier.xblast.sim.{GameSetup, Rules}

/** One client, as the hub sees it. Both calls must come back at once: the network is slow, the hub
  * is not.
  */
trait Connection:
  def send(bytes: Array[Byte]): Unit
  def close(): Unit

/** The whole server without its network: the people who are connected, the lobby, the rooms and
  * their matches.
  *
  * Everything happens in the four calls below, and they must all come from the same thread: no lock
  * in here. `tick` must be called 20 times per second.
  *
  * The hub trusts no client. Anything that is not allowed ends the connection (`Refused`) or is
  * answered by `Failed`; everything has a limit: the connections, the rooms, the people in a room,
  * the messages per second.
  *
  * @param random
  *   random numbers: for the codes of the rooms, the levels and their seeds
  */
final class Hub(levels: LevelSet, random: () => Int):
  import Hub.*
  import ServerMessage.*

  private final class Session(val connection: Connection):
    var name: Option[String] = None
    var room: Option[Room] = None
    var age = 0
    var budget = Burst
    var failures = 0

  private final class Running(val host: MatchHost, val seats: Array[Option[Session]]):
    var over = 0

  private final class Room(val code: String):
    var members = Vector.empty[Session]
    var settings = RoomSettings.Default
    var running: Option[Running] = None
    def players: Vector[Session] = members.take(Protocol.MaxPlayers)
    def names(sessions: Vector[Session]): Vector[String] = sessions.flatMap(_.name)
    def state: ServerMessage =
      RoomState(
        code,
        names(players),
        names(members.drop(Protocol.MaxPlayers)),
        settings,
        running.nonEmpty
      )

  // in the order in which they came
  private val sessions = mutable.LinkedHashMap.empty[Connection, Session]
  private val rooms = mutable.LinkedHashMap.empty[String, Room]
  private var lobbyChanged = false

  def connections: Int = sessions.size
  def roomCount: Int = rooms.size
  def matches: Int = rooms.values.count(_.running.nonEmpty)

  private def send(session: Session, message: ServerMessage): Unit =
    session.connection.send(Codec.encode(message))

  private def sendAll(room: Room, message: ServerMessage): Unit =
    val bytes = Codec.encode(message)
    room.members.foreach(_.connection.send(bytes))

  /** Somebody connects. */
  def connected(connection: Connection): Unit =
    if sessions.size >= MaxConnections then
      connection.send(Codec.encode(Refused("the server is full")))
      connection.close()
    else sessions(connection) = new Session(connection)

  /** The connection is over, for any reason. */
  def disconnected(connection: Connection): Unit =
    sessions.remove(connection).foreach { session =>
      leave(session)
      if session.name.nonEmpty then lobbyChanged = true
    }

  private def refuse(session: Session, reason: String): Unit =
    send(session, Refused(reason))
    session.connection.close()
    disconnected(session.connection)

  /** A message of a client. */
  def received(connection: Connection, bytes: Array[Byte]): Unit =
    sessions.get(connection).foreach { session =>
      session.budget -= 1
      if session.budget < 0 then refuse(session, "too many messages")
      else
        Codec.decodeClient(bytes) match
          case Left(_)        => refuse(session, "a message that the server does not know")
          case Right(message) => handle(session, message)
    }

  private def handle(session: Session, message: ClientMessage): Unit =
    import ClientMessage.*
    (message, session.name) match
      case (Hello(protocol, rules, name), None) =>
        if protocol != Protocol.Version || rules != Rules.Version then
          refuse(session, "another version of the game: load the page again")
        else if taken(name) then refuse(session, "somebody has this name already")
        else
          session.name = Some(name)
          send(session, Welcome(Protocol.Version, Rules.Version))
          lobbyChanged = true
      case (_, None) | (_: Hello, _) => refuse(session, "a message at the wrong time")
      case (Ping(time), _)           => send(session, Pong(time))
      case (Input(action), _)        =>
        for
          room <- session.room
          running <- room.running
        do
          val seat = running.seats.indexWhere(_.contains(session))
          if seat >= 0 then running.host.input(seat, action)
      case (Create, _) =>
        if session.room.nonEmpty then fail(session, "you are in a room")
        else if rooms.size >= MaxRooms then fail(session, "there are too many rooms")
        else
          val room = new Room(newCode())
          rooms(room.code) = room
          enter(session, room)
      case (Enter(code), _) =>
        if session.room.nonEmpty then fail(session, "you are in a room")
        else
          rooms.get(code) match
            case None =>
              // nobody finds a room by trying all the codes
              session.failures += 1
              if session.failures > MaxFailures then refuse(session, "too many wrong codes")
              else fail(session, "there is no room with this code")
            case Some(room) =>
              if room.members.length >= Protocol.MaxPlayers + Protocol.MaxWatchers then
                fail(session, "the room is full")
              else enter(session, room)
      case (Leave, _) =>
        if session.room.nonEmpty then
          leave(session)
          lobbyChanged = true
      case (Configure(settings), _) =>
        owned(session).foreach { room =>
          if settings.valid then
            room.settings = settings
            sendAll(room, room.state)
        }
      case (Start, _) => owned(session).foreach(start)

  private def fail(session: Session, reason: String): Unit = send(session, Failed(reason))

  private def taken(name: String): Boolean =
    val lower = name.toLowerCase
    sessions.values.exists(_.name.exists(_.toLowerCase == lower)) ||
    // the names of the bots are theirs
    GameSetup.DefaultNames.exists(_.toLowerCase == lower)

  private def newCode(): String =
    val letters = Protocol.CodeLetters
    Iterator
      .continually(
        String(Array.fill(Protocol.CodeLength)(letters((random() >>> 8) % letters.length)))
      )
      .find(code => !rooms.contains(code))
      .get

  /** The room of this session, if the session decides there and no match is on. */
  private def owned(session: Session): Option[Room] =
    session.room.flatMap { room =>
      if !room.members.headOption.contains(session) then
        fail(session, "the first player of the room decides")
        None
      else if room.running.nonEmpty then
        fail(session, "a match is on")
        None
      else Some(room)
    }

  private def enter(session: Session, room: Room): Unit =
    room.members :+= session
    session.room = Some(room)
    sendAll(room, room.state)
    // somebody who comes during a match watches it from where it is
    room.running.foreach { running =>
      send(session, MatchStart(running.host.setup, -1))
      running.host.history.foreach(send(session, _))
    }
    lobbyChanged = true

  private def leave(session: Session): Unit =
    session.room.foreach { room =>
      session.room = None
      room.members = room.members.filter(_ ne session)
      room.running.foreach { running =>
        val seat = running.seats.indexWhere(_.contains(session))
        if seat >= 0 then
          running.seats(seat) = None
          running.host.connect(seat, false)
        // a match without any of its players stops
        if running.seats.forall(_.isEmpty) then room.running = None
      }
      if room.members.isEmpty then rooms.remove(room.code)
      else sendAll(room, room.state)
      lobbyChanged = true
    }

  private def start(room: Room): Unit =
    val humans = room.players
    val settings = room.settings
    val bots = math.min(settings.bots, Protocol.MaxPlayers - humans.length)
    val players = humans.length + bots
    val teams = settings.teams != 0
    if players < 2 then
      fail(humans.head, "a match needs two players: wait for somebody, or take a bot")
    else if levels.suitable(players, teams).isEmpty then
      fail(humans.head, "there is no level for this match")
    else
      val setup = MatchSetup(
        room.names(humans) ++ GameSetup.DefaultNames.take(bots),
        Vector.tabulate(players)(p => if teams then 1 + p % settings.teams else 0),
        Vector.tabulate(players)(_ >= humans.length),
        settings.lives,
        settings.wins
      )
      val host = new MatchHost(
        setup,
        levels.get,
        _ => (levels.choose(players, teams, random()).get, random()),
        random()
      )
      val running =
        new Running(host, Array.tabulate(players)(p => humans.lift(p)))
      room.running = Some(running)
      sendAll(room, room.state)
      for member <- room.members do
        send(member, MatchStart(setup, running.seats.indexWhere(_.contains(member))))
      host.start().foreach(sendAll(room, _))
      lobbyChanged = true

  /** One frame of time: 50 milliseconds. */
  def tick(): Unit =
    // the list is copied: a session that is refused leaves it
    for session <- sessions.values.toVector do
      session.age += 1
      session.budget = math.min(Burst, session.budget + PerTick)
      if session.name.isEmpty && session.age > HelloTicks then refuse(session, "no name was given")
    for room <- rooms.values.toVector; running <- room.running do
      running.host.tick().foreach(sendAll(room, _))
      if running.host.phase == MatchPhase.Over then
        running.over += 1
        // the winner is on the screens for a while, then everybody is back in the room
        if running.over >= WinnerTicks then
          room.running = None
          sendAll(room, room.state)
          lobbyChanged = true
    if lobbyChanged then
      lobbyChanged = false
      val named = sessions.values.toVector.filter(_.name.nonEmpty)
      val state = Codec.encode(
        LobbyState(
          named.flatMap(_.name),
          rooms.values.toVector.map(r =>
            RoomSummary(r.code, r.names(r.players), r.running.nonEmpty)
          )
        )
      )
      named.filter(_.room.isEmpty).foreach(_.connection.send(state))

object Hub:
  val MaxConnections = 200
  val MaxRooms = 50

  /** the messages that a client can send at once, and how many more it gets with each tick (40 per
    * second)
    */
  val Burst = 60
  val PerTick = 2

  /** a client that does not give its name in 5 seconds is closed */
  val HelloTicks = 100

  /** wrong codes of rooms before the connection is closed */
  val MaxFailures = 20

  /** how long the winner of a match is shown: 10 seconds */
  val WinnerTicks = 200
