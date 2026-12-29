package org.bruchez.olivier.xblast.server

import scala.collection.mutable

import org.slf4j.LoggerFactory

import org.bruchez.olivier.xblast.protocol.*
import org.bruchez.olivier.xblast.sim.{GameSetup, LevelEdit, Rules}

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
  * Somebody whose connection is lost while in a room keeps the place for 30 seconds: with the token
  * of the `Welcome`, a new connection takes it again, in the room and in the match.
  *
  * The hub trusts no client. Anything that is not allowed ends the connection (`Refused`) or is
  * answered by `Failed`; everything has a limit: the connections, the rooms, the people in a room,
  * the messages per second.
  *
  * @param random
  *   random numbers: for the tokens, the codes of the rooms, the levels and their seeds
  * @param maxMatchTicks
  *   how long a match can be, in frames
  * @param keep
  *   keeps the replay of a match that ended, under the name that the hub chose; or nothing
  * @param accounts
  *   the accounts of the players, or nothing: then everybody is a guest
  * @param tell
  *   hears who comes and goes and what matches are played, for the journal of the server
  */
final class Hub(
    levels: LevelSet,
    random: () => Int,
    maxMatchTicks: Int = Hub.MaxMatchTicks,
    keep: Option[(String, Replay) => Unit] = None,
    accounts: Option[Accounts] = None,
    tell: Event => Unit = _ => ()
):
  import Hub.*
  import ServerMessage.*

  private final class Session(var connection: Option[Connection]):
    var name: Option[String] = None
    var token = 0L
    // the account of the player, and its line in the ranking list; nothing for a guest
    var account: Option[Long] = None
    var standing: Option[Standing] = None
    // the name and the password are being checked
    var pending = false
    var room: Option[Room] = None
    var age = 0
    var budget = Burst
    // what is left for questions about the rankings: they are work for the accounts
    var asks = AskBurst * AskTicks
    var failures = 0
    // the frames since the connection was lost
    var away = 0
    // the frame at which the session got its name
    var since = 0L
    def send(bytes: Array[Byte]): Unit = connection.foreach(_.send(bytes))

  /** @param rated
    *   for each player, the account that the match counts for, if any: as it was at the start
    */
  private final class Running(
      val host: MatchHost,
      val seats: Array[Option[Session]],
      val rated: Vector[Option[Long]]
  ):
    var over = 0
    // the frames since the match started, and since a player pressed a key
    var age = 0
    var quiet = 0
    val resyncs: mutable.Map[Session, Int] = mutable.Map.empty[Session, Int].withDefaultValue(0)
    def seat(session: Session): Int = seats.indexWhere(_.contains(session))

  private final class Room(val code: String):
    var members = Vector.empty[Session]
    var settings = RoomSettings.Default
    var running: Option[Running] = None
    // the level that the first player gave for the matches of the room
    var own: Option[LevelFile] = None
    def ownName: String = own.fold("")(Hub.levelName)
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
    // the members whose connection is lost now: the others see it
    def away: ServerMessage = Away(names(members.filter(_.connection.isEmpty)))

  private val log = LoggerFactory.getLogger(classOf[Hub])

  // the connections, in the order in which they came
  private val sessions = mutable.LinkedHashMap.empty[Connection, Session]
  // the people with a name, by their token: connected, or away for a short time
  private val named = mutable.LinkedHashMap.empty[Long, Session]
  private val rooms = mutable.LinkedHashMap.empty[String, Room]
  // the names of the accounts that are being made
  private val making = mutable.Set.empty[String]
  private var lobbyChanged = false
  // the frames since the lobby was sent
  private var lobbyQuiet = LobbyTicks
  // the frames since the start of the hub
  private var clock = 0L

  def connections: Int = sessions.size

  /** The people whose connection is lost, and who still have their place in a room. */
  def away: Int = named.values.count(_.connection.isEmpty)

  def roomCount: Int = rooms.size

  /** What a visitor may know before connecting: how many people have a name here, how many rooms
    * there are, and in how many of them no match is on. Numbers only, no name.
    */
  def presence: (Int, Int, Int) =
    (named.size, rooms.size, rooms.values.count(_.running.isEmpty))

  // what happened since the start, for the log of the server: numbers only
  private var matchesStarted = 0
  private var accountsMade = 0
  private var loginsRefused = 0

  /** For the log of the server: what the hub does now, and what happened since its start. No name
    * and no address.
    */
  def status: Hub.Status =
    Hub.Status(
      sessions.size,
      rooms.size,
      matches,
      matchesStarted,
      accountsMade,
      loginsRefused
    )
  def matches: Int = rooms.values.count(_.running.nonEmpty)

  private def send(session: Session, message: ServerMessage): Unit =
    session.send(Codec.encode(message))

  private def sendAll(room: Room, message: ServerMessage): Unit =
    val bytes = Codec.encode(message)
    room.members.foreach(_.send(bytes))

  /** Somebody connects. */
  def connected(connection: Connection): Unit =
    if sessions.size >= MaxConnections then
      connection.send(Codec.encode(Refused("the server is full")))
      connection.close()
    else sessions(connection) = new Session(Some(connection))

  /** The session is over: its place in a room and its name are free. */
  private def forget(session: Session): Unit =
    leave(session)
    if named.remove(session.token).nonEmpty then
      lobbyChanged = true
      // the time without a connection, at the end, is not time on the server
      val frames = clock - session.since - session.away
      session.name.foreach(name => tell(Event.Went(name, (frames / TicksPerSecond).toInt)))

  /** The player of this session in the match of its room, if it has one, is here or not. */
  private def present(session: Session, here: Boolean): Unit =
    for
      room <- session.room
      running <- room.running
    do
      val seat = running.seat(session)
      if seat >= 0 then running.host.connect(seat, here)

  /** The connection is over, for any reason. */
  def disconnected(connection: Connection): Unit =
    sessions.remove(connection).foreach { session =>
      session.connection = None
      // in a room, the place is kept for a while: the connection can come back
      if session.room.isEmpty then forget(session)
      else
        session.away = 0
        present(session, false)
        session.room.foreach(room => sendAll(room, room.away))
    }

  private def refuse(session: Session, reason: String): Unit =
    send(session, Refused(reason))
    session.connection.foreach { connection =>
      connection.close()
      sessions.remove(connection)
    }
    session.connection = None
    forget(session)

  private def newToken(): Long =
    Iterator
      .continually((random().toLong << 32) | (random().toLong & 0xffffffffL))
      .find(token => token != 0 && !named.contains(token))
      .get

  /** A new connection takes the place of a session that is known by its token. */
  private def resume(fresh: Session, known: Session): Unit =
    val connection = fresh.connection.get
    // the old connection, if the server has not seen yet that it is dead
    known.connection.foreach { old =>
      sessions.remove(old)
      old.close()
    }
    known.connection = Some(connection)
    known.away = 0
    sessions(connection) = known
    send(known, Welcome(Protocol.Version, Rules.Version, known.token))
    known.standing.foreach(standing => send(known, Signed(standing)))
    known.room match
      case None       => lobbyChanged = true
      case Some(room) =>
        send(known, room.state)
        if room.own.nonEmpty then send(known, RoomLevel(room.ownName))
        present(known, true)
        sendAll(room, room.away)
        room.running.foreach(again(known, _))

  /** A new connection takes the place of a session without its token. The session gets another
    * token: what had the place before, if it is still alive somewhere, cannot take it back, and the
    * two do not fight for it.
    */
  private def takeOver(fresh: Session, known: Session): Unit =
    named.remove(known.token)
    known.token = newToken()
    named(known.token) = known
    resume(fresh, known)

  /** The match from its start, for one client. */
  private def again(session: Session, running: Running): Unit =
    send(session, MatchStart(running.host.setup, running.seat(session)))
    running.host.history.foreach(send(session, _))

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

  private def hello(session: Session, name: String, token: Long): Unit =
    named.get(token).filter(_ => token != 0) match
      case Some(known) => resume(session, known)
      case None        =>
        // a guest whose connection is lost, in a room: a closed tab has no token any more, and
        // another browser never had it. The name is all that a guest has, so the name is enough
        // to come back. An account is safer: its place wants the password
        val lost =
          named.values.find(s => s.connection.isEmpty && s.account.isEmpty && s.name.contains(name))
        if lost.nonEmpty then takeOver(session, lost.get)
        else if taken(name) then refuse(session, Protocol.NameTaken)
        else if accounts.exists(_.registered(name)) then
          refuse(session, "this name has an account: log in with its password")
        else welcome(session, name)

  private def welcome(session: Session, name: String): Unit =
    session.name = Some(name)
    session.token = newToken()
    session.since = clock
    named(session.token) = session
    tell(Event.Came(name, session.account.nonEmpty))
    send(session, Welcome(Protocol.Version, Rules.Version, session.token))
    session.standing.foreach(standing => send(session, Signed(standing)))
    lobbyChanged = true

  /** A player with an account: the name and the password are checked somewhere else, and the answer
    * comes later.
    */
  private def login(session: Session, name: String, password: String, create: Boolean): Unit =
    accounts match
      case None          => refuse(session, "this server has no accounts")
      case Some(service) =>
        val key = name.toLowerCase
        if create && taken(name) then
          loginsRefused += 1
          refuse(session, Protocol.NameTaken)
        else
          session.pending = true
          if create then making += key
          service.login(name, password, create) { result =>
            if create then making -= key
            session.pending = false
            if result.isLeft then loginsRefused += 1 else if create then accountsMade += 1
            // the connection can be gone by now
            if session.connection.exists(sessions.get(_).exists(_ eq session)) then
              result match
                case Left(why)      => refuse(session, why)
                case Right(account) => signIn(session, account)
          }

  private def signIn(session: Session, account: Account): Unit =
    val standing = Standing(account.name, account.record.points, account.record.games)
    named.values.find(_.account.contains(account.id)) match
      // the same account from another place: the new connection takes the place of the old one
      case Some(known) =>
        known.standing = Some(standing)
        takeOver(session, known)
      case None =>
        if taken(account.name) then refuse(session, Protocol.NameTaken)
        else
          session.account = Some(account.id)
          session.standing = Some(standing)
          welcome(session, account.name)

  private def handle(session: Session, message: ClientMessage): Unit =
    import ClientMessage.*
    (message, session.name) match
      case (Hello(protocol, rules, name, token), None) if !session.pending =>
        if protocol != Protocol.Version || rules != Rules.Version then
          refuse(session, "another version of the game: load the page again")
        else hello(session, name, token)
      case (Login(protocol, rules, name, password, create), None) if !session.pending =>
        if protocol != Protocol.Version || rules != Rules.Version then
          refuse(session, "another version of the game: load the page again")
        else login(session, name, password, create)
      case (_, None) | (_: Hello, _) | (_: Login, _) =>
        refuse(session, "a message at the wrong time")
      case (Ping(time), _)   => send(session, Pong(time))
      case (AskStandings, _) =>
        asking(session) { service =>
          service.standings(Protocol.MaxStandings)(list => send(session, Standings(list)))
        }
      case (AskGames(name), _) =>
        asking(session) { service =>
          service.games(name, Protocol.MaxGames)(games => send(session, Games(name, games)))
        }
      case (Input(action), _) =>
        for
          room <- session.room
          running <- room.running
        do
          val seat = running.seat(session)
          if seat >= 0 then
            running.quiet = 0
            running.host.input(seat, action)
      case (Resync, _) =>
        session.room.flatMap(_.running) match
          case None          => fail(session, "there is no match")
          case Some(running) =>
            // the whole match is a long answer to a short question: not too often
            running.resyncs(session) += 1
            if running.resyncs(session) > MaxResyncs then
              fail(session, "the match cannot be sent again")
            else again(session, running)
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
      case (Start, _)                               => owned(session).foreach(start)
      case (ChangePassword(old, fresh), Some(name)) =>
        (accounts, session.account) match
          case (Some(service), Some(_)) =>
            // a password is work to check: one at a time, and not many in a row
            if session.pending || session.asks < AskTicks * AskBurst then
              fail(session, "too many questions: wait a moment")
            else
              session.asks = 0
              session.pending = true
              service.changePassword(name, old, fresh) { problem =>
                session.pending = false
                problem match
                  case Some(why) => fail(session, why)
                  case None      => send(session, PasswordChanged)
              }
          case _ => fail(session, "only a player with an account has a password")
      case (SetLevel(text), _) =>
        // a level is work to read: a few at once, then one per second
        if session.asks < AskTicks then fail(session, "too many questions: wait a moment")
        else
          session.asks -= AskTicks
          owned(session).foreach(setLevel(session, _, text))

  private def fail(session: Session, reason: String): Unit = send(session, Failed(reason))

  /** A question about the rankings: a few at once, then one per second. */
  private def asking(session: Session)(ask: Accounts => Unit): Unit =
    accounts match
      case None          => fail(session, "this server has no accounts")
      case Some(service) =>
        if session.asks < AskTicks then fail(session, "too many questions: wait a moment")
        else
          session.asks -= AskTicks
          ask(service)

  private def taken(name: String): Boolean =
    val lower = name.toLowerCase
    named.values.exists(_.name.exists(_.toLowerCase == lower)) || making(lower) ||
    // the names of the bots are theirs
    GameSetup.DefaultNames.exists(_.toLowerCase == lower)

  private def letter(): Char =
    Protocol.CodeLetters((random() >>> 8) % Protocol.CodeLetters.length)

  private def newCode(): String =
    Iterator
      .continually(String(Array.fill(Protocol.CodeLength)(letter())))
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

  /** The first player of a room gives a level for its matches, or takes it back. */
  private def setLevel(session: Session, room: Room, text: String): Unit =
    if text.isEmpty then
      if room.own.nonEmpty then
        room.own = None
        sendAll(room, RoomLevel(""))
    else
      LevelEdit.problems(text).headOption match
        case Some(problem) => fail(session, s"this level cannot be played: $problem")
        case None          =>
          room.own = Some(new LevelFile(Protocol.OwnLevel, text))
          sendAll(room, RoomLevel(room.ownName))

  private def enter(session: Session, room: Room): Unit =
    room.members :+= session
    session.room = Some(room)
    session.name.foreach(name => tell(Event.Entered(name, room.code)))
    sendAll(room, room.state)
    if room.members.exists(_.connection.isEmpty) then send(session, room.away)
    if room.own.nonEmpty then send(session, RoomLevel(room.ownName))
    // somebody who comes during a match watches it from where it is
    room.running.foreach(again(session, _))
    lobbyChanged = true

  private def leave(session: Session): Unit =
    session.room.foreach { room =>
      session.room = None
      room.members = room.members.filter(_ ne session)
      room.running.foreach { running =>
        val seat = running.seat(session)
        if seat >= 0 then
          running.seats(seat) = None
          running.host.connect(seat, false)
        // a match without any of its players stops
        if running.seats.forall(_.isEmpty) then
          // the time for which the place of the last one was kept is not time of the match
          if running.over == 0 then ended(room, running, "left", session.away)
          room.running = None
      }
      if room.members.isEmpty then rooms.remove(room.code)
      else
        sendAll(room, room.state)
        // somebody whose connection did not come back: the list of the lost ones is shorter
        if session.connection.isEmpty then sendAll(room, room.away)
      lobbyChanged = true
    }

  /** For the journal: the match of this room is over, one way or another. */
  private def ended(room: Room, running: Running, how: String, empty: Int = 0): Unit =
    val seconds = math.max(0, running.age - empty) / TicksPerSecond
    tell(Event.MatchEnded(room.code, seconds, running.host.levelIndex + 1, how))

  private def start(room: Room): Unit =
    val humans = room.players
    val settings = room.settings
    val bots = math.min(settings.bots, Protocol.MaxPlayers - humans.length)
    val players = humans.length + bots
    val teams = settings.teams != 0
    val own = room.own
    // the players that the level of the room has a place for
    val places = own
      .flatMap(_.config.toOption)
      .map(level => math.min(level.startPositions.length, level.playersAllowed))
    if players < 2 then
      fail(humans.head, "a match needs two players: wait for somebody, or take a bot")
    else if places.exists(_ < players) then
      fail(humans.head, s"the level of the room has no place for $players players")
    else if own.isEmpty && levels.suitable(players, teams).isEmpty then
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
        name => own.filter(_.name == name).orElse(levels.get(name)),
        _ =>
          own match
            case Some(file) => (file.name, random())
            case None       => (levels.choose(players, teams, random()).get, random())
        ,
        random(),
        own.toVector
      )
      // a match on a level that somebody made does not count for the ranking: nobody has an
      // account in it
      val running = new Running(
        host,
        Array.tabulate(players)(p => humans.lift(p)),
        Vector.tabulate(players)(p => humans.lift(p).flatMap(_.account).filter(_ => own.isEmpty))
      )
      room.running = Some(running)
      matchesStarted += 1
      tell(Event.MatchStarted(room.code, room.names(humans), bots))
      sendAll(room, room.state)
      for member <- room.members do send(member, MatchStart(setup, running.seat(member)))
      // somebody whose connection is lost at this moment has a player all the same
      room.members.filter(_.connection.isEmpty).foreach(present(_, false))
      host.start().foreach(sendAll(room, _))
      lobbyChanged = true

  /** One frame of time: 50 milliseconds. */
  def tick(): Unit =
    clock += 1
    // the lists are copied: a session that is refused or forgotten leaves them
    for session <- sessions.values.toVector do
      session.age += 1
      session.budget = math.min(Burst, session.budget + PerTick)
      session.asks = math.min(AskBurst * AskTicks, session.asks + 1)
      if session.name.isEmpty && session.age > HelloTicks then refuse(session, "no name was given")
    // the people whose connection does not come back lose their place
    for session <- named.values.toVector if session.connection.isEmpty do
      session.away += 1
      if session.away > GraceTicks then forget(session)
    for room <- rooms.values.toVector; running <- room.running do
      // a match that fails is stopped: the other rooms go on
      val failed =
        try
          running.host.tick().foreach(sendAll(room, _))
          false
        catch
          case e: Exception =>
            log.error("a match failed", e)
            true
      running.age += 1
      running.quiet += 1
      // a match that nobody plays, or that never ends, does not stay for ever
      val stop =
        if failed then Some("the match was stopped: the server could not go on with it")
        else if running.quiet > IdleTicks then
          Some("the match was stopped: nobody played for 5 minutes")
        else if running.age > maxMatchTicks then Some("the match was stopped: it was too long")
        else None
      for reason <- stop do
        ended(room, running, "stopped")
        room.running = None
        sendAll(room, Failed(reason))
        sendAll(room, room.state)
        lobbyChanged = true
      if stop.isEmpty && running.host.phase == MatchPhase.Over then
        running.over += 1
        // the match just ended: it can be watched again
        if running.over == 1 then
          ended(room, running, "over")
          val replay = keep.map { save =>
            val id = String(Array.fill(Protocol.ReplayIdLength)(letter()))
            save(id, Replay.of(running.host))
            sendAll(room, ReplaySaved(id))
            id
          }
          rank(room, running, replay)
        // the winner is on the screens for a while, then everybody is back in the room
        if running.over >= WinnerTicks then
          room.running = None
          sendAll(room, room.state)
          lobbyChanged = true
    // the lobby goes to everybody who is in it: not more than twice per second
    lobbyQuiet += 1
    if lobbyChanged && lobbyQuiet >= LobbyTicks then
      lobbyChanged = false
      lobbyQuiet = 0
      val all = named.values.toVector
      val state = Codec.encode(
        LobbyState(
          all.flatMap(_.name),
          rooms.values.toVector.map(r =>
            RoomSummary(r.code, r.names(r.players), r.running.nonEmpty)
          )
        )
      )
      all.filter(_.room.isEmpty).foreach(_.send(state))

  /** A match came to its end: it counts for the ranking of its players who have an account, if they
    * are two or more. Bots and guests are not in it.
    *
    * Somebody who left the match before it was decided is in it, with no level won: leaving never
    * pays. If nobody who stayed won a level, the match does not count.
    */
  private def rank(room: Room, running: Running, replay: Option[String]): Unit =
    for
      service <- accounts
      game <- running.host.game
    do
      val players = running.rated.zipWithIndex.collect { case (Some(account), seat) =>
        account -> (if running.host.left(seat) then 0 else game.players(seat).victories)
      }
      if players.length >= 2 then
        service.record(players, replay, running.host.levelIndex + 1) { changes =>
          if changes.nonEmpty then
            // the room hears what the match did; then each player hears the new ranking
            if rooms.get(room.code).exists(_ eq room) then sendAll(room, Ranked(changes))
            for
              change <- changes
              session <- named.values.find(_.name.contains(change.name))
              standing <- session.standing
            do
              val now = standing.copy(points = change.after, games = standing.games + 1)
              session.standing = Some(now)
              send(session, Signed(now))
        }

object Hub:
  /** @param connections
    *   the connections now
    * @param rooms
    *   the rooms now
    * @param playing
    *   the rooms with a match now
    * @param matches
    *   the matches since the start
    * @param accounts
    *   the accounts made since the start
    * @param refused
    *   the logins refused since the start
    */
  final case class Status(
      connections: Int,
      rooms: Int,
      playing: Int,
      matches: Int,
      accounts: Int,
      refused: Int
  )

  /** `tick` is called so many times per second */
  val TicksPerSecond = 20

  val MaxConnections = 200
  val MaxRooms = 50

  /** the messages that a client can send at once, and how many more it gets with each tick (40 per
    * second)
    */
  val Burst = 60
  val PerTick = 2

  /** the questions about the rankings that a client can ask at once, and the frames for one more:
    * one per second
    */
  val AskBurst = 5
  val AskTicks = 20

  /** The name of a level that somebody made, as the room shows it. */
  def levelName(file: LevelFile): String =
    val name = file.config.toOption.fold("")(_.name).filter(c => c >= ' ' && c < 0x7f).trim
    if name.isEmpty then "a level without a name" else name.take(40)

  /** a client that does not give its name in 5 seconds is closed */
  val HelloTicks = 100

  /** wrong codes of rooms before the connection is closed */
  val MaxFailures = 20

  /** how long somebody whose connection is lost keeps the place in a room: 30 seconds */
  val GraceTicks = 600

  /** how often one client can ask for the whole match again, in one match */
  val MaxResyncs = 5

  /** the frames between two messages about the lobby: half a second */
  val LobbyTicks = 10

  /** a match without any key of a player for 5 minutes is stopped */
  val IdleTicks = 6000

  /** a match is stopped after 2 hours */
  val MaxMatchTicks = 144000

  /** how long the winner of a match is shown: 10 seconds */
  val WinnerTicks = 200
