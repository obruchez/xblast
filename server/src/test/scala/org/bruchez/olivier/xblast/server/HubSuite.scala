package org.bruchez.olivier.xblast.server

import scala.collection.mutable

import org.bruchez.olivier.xblast.protocol.*
import org.bruchez.olivier.xblast.sim.LevelEdit
import org.bruchez.olivier.xblast.sim.ReferenceData

/** The hub with clients that are objects of the test: no network. */
class HubSuite extends munit.FunSuite:

  import ClientMessage.*
  import ServerMessage.*

  private val files: Map[String, LevelFile] =
    ReferenceData.levels.map((name, text) => name -> new LevelFile(name, text))
  private val levels = new LevelSet(files)

  private def newHub(seed: Int = 1): Hub =
    val random = new java.util.Random(seed)
    new Hub(levels, () => random.nextInt())

  /** A client: it keeps what the server sends, and follows the matches like a real one. */
  private final class Client(hub: Hub) extends Connection:
    private val got = mutable.ArrayBuffer.empty[ServerMessage]
    var closed = false
    var token = 0L
    var view: Option[MatchView] = None
    var room: Option[RoomState] = None
    var lobby: Option[LobbyState] = None

    def send(bytes: Array[Byte]): Unit =
      assert(!closed, "a message after the end")
      val message = Codec.decodeServer(bytes).fold(e => fail(s"the server sends: $e"), identity)
      got += message
      message match
        case m: MatchStart =>
          val v = new MatchView(files.get)
          v.receive(m)
          view = Some(v)
        case m: RoomState  => room = Some(m)
        case m: LobbyState => lobby = Some(m)
        case m             => view.foreach(_.receive(m))
    def close(): Unit = closed = true

    def say(message: ClientMessage): Unit = hub.received(this, Codec.encode(message))

    /** What came since the last call. */
    def news(): Vector[ServerMessage] =
      val all = got.toVector
      got.clear()
      all

    hub.connected(this)

  private def client(hub: Hub, name: String): Client =
    val c = new Client(hub)
    c.say(Hello(Protocol.Version, 1, name))
    c.news() match
      case Vector(Welcome(Protocol.Version, 1, token)) =>
        assert(token != 0)
        c.token = token
      case other => fail(s"no welcome: $other")
    c

  /** Enough frames for the next message about the lobby to go out. */
  private def settle(hub: Hub): Unit = for _ <- 0 until Hub.LobbyTicks do hub.tick()

  /** A room with these people, the first one decides. */
  private def room(hub: Hub, names: String*): (String, Vector[Client]) =
    val all = names.toVector.map(client(hub, _))
    all.head.say(Create)
    val code = all.head.room.get.code
    all.tail.foreach(_.say(Enter(code)))
    all.foreach(_.news())
    (code, all)

  test("the reference levels are enough for the tests") {
    assert(levels.size >= 16, levels.size)
    for players <- 2 to 4 do assert(levels.suitable(players, false).nonEmpty, players)
    assert(levels.suitable(4, true).nonEmpty)
    assertEquals(levels.choose(2, false, -7).map(levels.suitable(2, false).contains), Some(true))
    assertEquals(levels.get("no such level"), None)
  }

  test("the lobby, a room, a whole match with a bot and somebody who watches, back to the room") {
    val hub = newHub()
    val ann = client(hub, "Ann")
    hub.tick()
    assertEquals(ann.news(), Vector[ServerMessage](LobbyState(Vector("Ann"), Vector.empty)))
    ann.say(Create)
    val code = ann.room.get.code
    assert(Protocol.validCode(code), code)
    assertEquals(
      ann.news(),
      Vector[ServerMessage](
        RoomState(code, Vector("Ann"), Vector.empty, RoomSettings.Default, false)
      )
    )
    val bob = client(hub, "Bob")
    settle(hub)
    // the lobby is for the people who are in no room
    assertEquals(ann.news(), Vector.empty)
    assertEquals(
      bob.news(),
      Vector[ServerMessage](
        LobbyState(Vector("Ann", "Bob"), Vector(RoomSummary(code, Vector("Ann"), false)))
      )
    )
    bob.say(Enter(code))
    val both = new RoomState(code, Vector("Ann", "Bob"), Vector.empty, RoomSettings.Default, false)
    assertEquals(ann.news(), Vector[ServerMessage](both))
    assertEquals(bob.news(), Vector[ServerMessage](both))

    // only the first player decides
    val settings = RoomSettings(bots = 1, lives = 1, wins = 2, teams = 0)
    bob.say(Configure(settings))
    bob.say(Start)
    assertEquals(bob.news().map(_.isInstanceOf[Failed]), Vector(true, true))
    assertEquals(ann.news(), Vector.empty)
    ann.say(Configure(settings))
    assertEquals(bob.news(), Vector[ServerMessage](both.copy(settings = settings)))
    ann.say(Start)
    val setup = MatchSetup(
      Vector("Ann", "Bob", "Olli"),
      Vector(0, 0, 0),
      Vector(false, false, true),
      lives = 1,
      wins = 2
    )
    val start = bob.news()
    assertEquals(
      start.take(2),
      Vector(both.copy(settings = settings, playing = true), MatchStart(setup, 1))
    )
    assert(start(2).isInstanceOf[LevelStart])
    assertEquals(start.length, 3)
    assertEquals(ann.news().collectFirst { case MatchStart(s, you) => (s, you) }, Some((setup, 0)))
    assertEquals(hub.matches, 1)
    // no settings and no second match during a match
    ann.say(Configure(RoomSettings.Default))
    ann.say(Start)
    assertEquals(ann.news().map(_.isInstanceOf[Failed]), Vector(true, true))

    val keys = new scala.util.Random(4)
    def key(): Int = keys.nextInt(8) match
      case d if d < 5 => 1 + d
      case 7          => 0x10
      case _          => 0x08
    var carl: Option[Client] = None
    var ticks = 0
    while ann.room.exists(_.playing) && ticks < 200000 do
      ticks += 1
      if keys.nextInt(3) == 0 then ann.say(Input(key()))
      if keys.nextInt(3) == 0 then bob.say(Input(key()))
      // somebody comes in the middle of the first level, and tries to play
      if ticks == 150 then
        val c = client(hub, "Carl")
        c.say(Enter(code))
        assertEquals(
          c.news().take(2),
          Vector(
            RoomState(code, Vector("Ann", "Bob", "Carl"), Vector.empty, settings, true),
            MatchStart(setup, -1)
          )
        )
        carl = Some(c)
      carl.foreach(_.say(Input(0x08)))
      hub.tick()
      for c <- Vector(ann, bob) ++ carl do assertEquals(c.view.get.problem, None)
    assert(ticks > 150 && ticks < 200000, ticks)
    assertEquals(hub.matches, 0)
    val views = Vector(ann, bob, carl.get).map(_.view.get)
    for view <- views do
      assertEquals(view.phase, MatchPhase.Over)
      assert(view.levelIndex >= 1)
      assertEquals(view.game.get.state.hash, views.head.game.get.state.hash)
    assertEquals(views.map(_.you), Vector(0, 1, -1))
    val game = views.head.game.get
    assert(game.maxNumWins == 2 || game.players.count(_.inActive == 0) <= 1)
    // the winner was shown for 10 seconds, then everybody is back in the room, and Carl plays
    val last = ann.news()
    assertEquals(
      last.last,
      RoomState(code, Vector("Ann", "Bob", "Carl"), Vector.empty, settings, false)
    )
    assertEquals(last.indexOf(MatchEnd), last.length - 2)
    ann.say(Start)
    assertEquals(
      carl.get.news().collectFirst { case MatchStart(s, you) => (s.names, you) },
      Some((Vector("Ann", "Bob", "Carl", "Olli"), 2))
    )
  }

  test("a key goes to the player of the client, and to nobody else") {
    val hub = newHub()
    val (_, Vector(ann, bob, carl)) = room(hub, "Ann", "Bob", "Carl"): @unchecked
    ann.say(Configure(RoomSettings(bots = 0, lives = 3, wins = 3, teams = 0)))
    ann.say(Start)
    val dora = client(hub, "Dora")
    dora.say(Enter(ann.room.get.code))
    for c <- Vector(ann, bob, carl, dora) do c.say(Input(0x08))
    hub.tick()
    Vector(ann, bob, carl, dora).foreach(_.news())
    bob.say(Input(5))
    carl.say(Input(3))
    dora.say(Input(2))
    hub.tick()
    assertEquals(ann.news(), Vector[ServerMessage](Frames(1, Vector(0, 5, 3))))
    assertEquals(dora.news(), Vector[ServerMessage](Frames(1, Vector(0, 5, 3))))
    // a key outside a room, or outside a match, does nothing
    val eve = client(hub, "Eve")
    eve.say(Input(5))
    eve.say(Ping(77))
    assertEquals(eve.news(), Vector[ServerMessage](Pong(77)))
  }

  test("teams: the players go to them in turn") {
    val hub = newHub()
    val (_, Vector(ann, bob)) = room(hub, "Ann", "Bob"): @unchecked
    ann.say(Configure(RoomSettings(bots = 2, lives = 2, wins = 1, teams = 2)))
    ann.say(Start)
    val setup = bob.news().collectFirst { case MatchStart(s, 1) => s }.get
    assertEquals(setup.teams, Vector(1, 2, 1, 2))
    assertEquals(setup.names, Vector("Ann", "Bob", "Olli", "Norbert"))
    assertEquals(setup.bots, Vector(false, false, true, true))
    val level = bob.view.get.game.get.level
    assert((level.gameMode & LevelSet.TeamMode) != 0)
    // five bots with two players: only four have a place
    val (_, Vector(carl, dora)) = room(hub, "Carl", "Dora"): @unchecked
    carl.say(Configure(RoomSettings(bots = 5, lives = 2, wins = 1, teams = 3)))
    carl.say(Start)
    val six = dora.news().collectFirst { case MatchStart(s, 1) => s }.get
    assertEquals(six.teams, Vector(1, 2, 3, 1, 2, 3))
    assertEquals(six.players, 6)
    // alone and without a bot: no match
    val (_, Vector(eve)) = room(hub, "Eve"): @unchecked
    eve.say(Configure(RoomSettings(bots = 0, lives = 2, wins = 1, teams = 0)))
    eve.news()
    eve.say(Start)
    assert(eve.news().head.isInstanceOf[Failed])
    assertEquals(hub.matches, 2)
  }

  test("what the server refuses ends the connection") {
    val hub = newHub()
    def refused(c: Client): Boolean =
      val news = c.news()
      news.length == 1 && news.head.isInstanceOf[Refused] && c.closed
    val ann = client(hub, "Ann")
    // another version of the messages, or of the rules
    val old = new Client(hub)
    old.say(Hello(Protocol.Version + 1, 1, "Old"))
    assert(refused(old))
    val other = new Client(hub)
    other.say(Hello(Protocol.Version, 2, "Other"))
    assert(refused(other))
    // a name that somebody has, or that a bot has, whatever the case of the letters
    for name <- Seq("Ann", "ANN", "ann", "Olli", "harald") do
      val c = new Client(hub)
      c.say(Hello(Protocol.Version, 1, name))
      assert(refused(c), name)
    // anything before the name, and a second name
    for message <- Seq(Create, Enter("ABC234"), Leave, Start, Input(1), Ping(1)) do
      val c = new Client(hub)
      c.say(message)
      assert(refused(c), message)
    ann.say(Hello(Protocol.Version, 1, "Ann 2"))
    assert(refused(ann))
    // bytes that are no message
    val bob = client(hub, "Bob")
    hub.received(bob, Array[Byte](99, 1, 2))
    assert(refused(bob))
    // nothing is left of them, and their names are free
    assertEquals(hub.connections, 0)
    hub.received(bob, Codec.encode(Create))
    assertEquals(hub.roomCount, 0)
    client(hub, "Ann")
    client(hub, "Bob")
    assertEquals(hub.connections, 2)
  }

  test("limits: the messages per second, the time to give a name, the connections") {
    val hub = newHub()
    val ann = client(hub, "Ann")
    // 59 more messages at once are fine, the next one is too much
    for i <- 1 until Hub.Burst do ann.say(Ping(i))
    assertEquals(ann.news().length, Hub.Burst - 1)
    assert(!ann.closed)
    ann.say(Ping(0))
    assert(ann.closed)
    assert(ann.news().head.isInstanceOf[Refused])
    // 40 messages per second for ever are fine
    val bob = client(hub, "Bob")
    for _ <- 0 until 400 do
      hub.tick()
      bob.say(Ping(1))
      bob.say(Ping(2))
    assert(!bob.closed)
    // somebody who says nothing
    val silent = new Client(hub)
    for _ <- 0 until Hub.HelloTicks do hub.tick()
    assert(!silent.closed)
    hub.tick()
    assert(silent.closed)
    assertEquals(hub.connections, 1)
    // the server is full
    val many = Vector.tabulate(Hub.MaxConnections - 1)(i => client(hub, s"Guest $i"))
    assertEquals(hub.connections, Hub.MaxConnections)
    val late = new Client(hub)
    assert(late.closed)
    assert(late.news().head.isInstanceOf[Refused])
    hub.disconnected(many.head)
    assert(!new Client(hub).closed)
    // everybody in the lobby hears who is here: the message has a place for all the names
    hub.tick()
    assertEquals(many(1).lobby.get.online.length, Hub.MaxConnections - 1)
  }

  test("rooms: wrong codes, a full room, too many rooms, the people who leave") {
    val hub = newHub()
    val (code, Vector(ann, bob, carl)) = room(hub, "Ann", "Bob", "Carl"): @unchecked
    // in a room already
    bob.say(Create)
    bob.say(Enter(code))
    assertEquals(bob.news().map(_.isInstanceOf[Failed]), Vector(true, true))
    assertEquals(hub.roomCount, 1)
    // a code that no room has: a few times, then the connection is closed
    val guesser = client(hub, "Guesser")
    val wrong = if code == "AAAAAA" then "BBBBBB" else "AAAAAA"
    for _ <- 0 until Hub.MaxFailures do guesser.say(Enter(wrong))
    assertEquals(guesser.news().count(_.isInstanceOf[Failed]), Hub.MaxFailures)
    assert(!guesser.closed)
    hub.tick()
    guesser.say(Enter(wrong))
    assert(guesser.closed)
    // the room takes 6 players and 20 people who watch
    val more = Vector.tabulate(Protocol.MaxPlayers + Protocol.MaxWatchers - 3) { i =>
      val c = client(hub, s"Guest $i")
      c.say(Enter(code))
      c
    }
    val full = more.last.room.get
    assertEquals(full.players, Vector("Ann", "Bob", "Carl", "Guest 0", "Guest 1", "Guest 2"))
    assertEquals(full.watchers.length, Protocol.MaxWatchers)
    val late = client(hub, "Late")
    late.say(Enter(code))
    assertEquals(late.news().map(_.isInstanceOf[Failed]), Vector(true))
    // the first player leaves: the next one decides, and the first who watched plays
    ann.say(Leave)
    settle(hub)
    assertEquals(ann.lobby.get.rooms.map(_.players.head), Vector("Bob"))
    assertEquals(bob.room.get.players.last, "Guest 3")
    assertEquals(bob.room.get.watchers.length, Protocol.MaxWatchers - 1)
    bob.say(Configure(RoomSettings(0, 1, 1, 0)))
    assertEquals(carl.room.get.settings, RoomSettings(0, 1, 1, 0))
    late.say(Enter(code))
    assertEquals(late.room.map(_.watchers.last), Some("Late"))
    // a connection that is lost: the place is kept for 30 seconds, then it is like somebody
    // who leaves
    hub.disconnected(bob)
    for _ <- 0 until Hub.GraceTicks do hub.tick()
    assertEquals(carl.room.get.players.head, "Bob")
    hub.tick()
    assertEquals(carl.room.get.players.head, "Carl")
    // the last one leaves: the room is gone
    (Vector(carl, late) ++ more).foreach(_.say(Leave))
    assertEquals(hub.roomCount, 0)
    settle(hub)
    assertEquals(late.lobby.get.rooms, Vector.empty)
    // too many rooms
    val owners = Vector.tabulate(Hub.MaxRooms)(i => client(hub, s"Owner $i"))
    owners.foreach(_.say(Create))
    assertEquals(hub.roomCount, Hub.MaxRooms)
    assertEquals(owners.map(_.room.get.code).distinct.length, Hub.MaxRooms)
    late.news()
    late.say(Create)
    assertEquals(late.news().map(_.isInstanceOf[Failed]), Vector(true))
    settle(hub)
    assertEquals(late.lobby.get.rooms.length, Hub.MaxRooms)
  }

  test(
    "a player who leaves a match is out at the next level; without its players the match stops"
  ) {
    val hub = newHub(3)
    val (code, Vector(ann, bob, carl)) = room(hub, "Ann", "Bob", "Carl"): @unchecked
    ann.say(Configure(RoomSettings(bots = 1, lives = 1, wins = 9, teams = 0)))
    ann.say(Start)
    val dora = client(hub, "Dora")
    dora.say(Enter(code))
    Vector(ann, bob, carl, dora).foreach(_.news())
    for _ <- 0 until 5 do hub.tick()
    // Bob leaves: his player stands still until the level is over
    bob.say(Leave)
    assertEquals(
      ann.news().head,
      RoomState(code, Vector("Ann", "Carl", "Dora"), Vector.empty, ann.room.get.settings, true)
    )
    var ticks = 0
    while ann.view.get.levelIndex < 1 && ticks < 100000 do
      ticks += 1
      ann.say(Input(0x08))
      carl.say(Input(0x08))
      hub.tick()
    val news = ann.news()
    assert(news.contains(Dropped(1)), ticks)
    assertEquals(ann.view.get.problem, None)
    assertEquals(dora.view.get.problem, None)
    assertEquals(ann.view.get.game.get.players(1).inActive, 1)
    // Dora came during the match: she watches, also at the next level
    assertEquals(dora.view.get.you, -1)
    // the two other players leave: the match stops, and Dora has the room
    ann.say(Leave)
    assertEquals(hub.matches, 1)
    carl.say(Leave)
    assertEquals(hub.matches, 0)
    assertEquals(
      dora.news().last,
      RoomState(code, Vector("Dora"), Vector.empty, dora.room.get.settings, false)
    )
    dora.say(Start)
    assertEquals(
      dora.news().collectFirst { case MatchStart(s, 0) => s.names },
      Some(Vector("Dora", "Olli"))
    )
    // the last one leaves in the middle of the match: nothing is left
    dora.say(Leave)
    assertEquals(hub.roomCount, 0)
    assertEquals(hub.matches, 0)
    settle(hub)
    assertEquals(
      ann.lobby,
      Some(new LobbyState(Vector("Ann", "Bob", "Carl", "Dora"), Vector.empty))
    )
  }

  test("a lost connection: the place is kept for 30 seconds, and the token gives it back") {
    val hub = newHub(5)
    val (code, Vector(ann, bob)) = room(hub, "Ann", "Bob"): @unchecked
    val settings = RoomSettings(bots = 1, lives = 3, wins = 9, teams = 0)
    ann.say(Configure(settings))
    ann.say(Start)
    for c <- Vector(ann, bob) do c.say(Input(0x08))
    for _ <- 0 until 30 do hub.tick()
    Vector(ann, bob).foreach(_.news())
    val setup = ann.view.get.setup.get

    // Bob's connection is lost. He keeps his place, he may come back: Ann hears only that he has
    // no connection now
    hub.disconnected(bob)
    assertEquals((hub.connections, hub.away), (1, 1))
    assertEquals(ann.news(), Vector(Away(Vector("Bob"))))
    // his name is still his: nobody gets a name that is nearly the same
    val thief = new Client(hub)
    thief.say(Hello(Protocol.Version, 1, "BOB"))
    assert(thief.news().head.isInstanceOf[Refused])
    assert(thief.closed)
    for _ <- 0 until 100 do hub.tick()
    ann.news()

    // he comes back with his token: the room, his player, and the match from its start
    val back = new Client(hub)
    back.say(Hello(Protocol.Version, 1, "Bob", bob.token))
    val news = back.news()
    assertEquals(
      news.take(4),
      Vector(
        Welcome(Protocol.Version, 1, bob.token),
        RoomState(code, Vector("Ann", "Bob"), Vector.empty, settings, true),
        Away(Vector.empty),
        MatchStart(setup, 1)
      )
    )
    // Ann hears that he is back
    assert(ann.news().contains(Away(Vector.empty)))
    assert(!news.contains(Dropped(1)))
    assertEquals(back.view.get.problem, None)
    assertEquals(back.view.get.game.get.gameTime, ann.view.get.game.get.gameTime)
    assertEquals(back.view.get.game.get.state.hash, ann.view.get.game.get.state.hash)
    assertEquals((hub.connections, hub.away), (2, 0))
    // his keys count again
    back.say(Input(5))
    hub.tick()
    assertEquals(ann.news().collectFirst { case Frames(_, actions) => actions(1) }, Some(5))

    // Ann's network changes: her new connection is there before the server sees that the old
    // one is dead. The new one takes the place, the old one is closed
    val ann2 = new Client(hub)
    ann2.say(Hello(Protocol.Version, 1, "Ann", ann.token))
    assert(ann.closed)
    assertEquals(ann2.news().head, Welcome(Protocol.Version, 1, ann.token))
    assertEquals(ann2.view.get.you, 0)
    hub.disconnected(ann)
    assertEquals((hub.connections, hub.away), (2, 0))
    back.news()
    ann2.say(Input(3))
    hub.tick()
    assertEquals(back.news().collectFirst { case Frames(_, actions) => actions(0) }, Some(3))
    assertEquals(ann2.view.get.problem, None)

    // Bob is away for more than 30 seconds: his place is free, and so is his name
    ann2.news()
    hub.disconnected(back)
    assertEquals(ann2.news(), Vector(Away(Vector("Bob"))))
    for _ <- 0 until Hub.GraceTicks do hub.tick()
    assertEquals(hub.away, 1)
    assertEquals(ann2.room.get.players, Vector("Ann", "Bob"))
    ann2.news()
    hub.tick()
    assertEquals(hub.away, 0)
    assertEquals(ann2.room.get.players, Vector("Ann"))
    // the room without him, and nobody is away any more
    val after = ann2.news()
    assert(after.indexOf(Away(Vector.empty)) > after.indexWhere(_.isInstanceOf[RoomState]))
    // his old token is worth nothing now: he is somebody new, in the lobby
    val again = new Client(hub)
    again.say(Hello(Protocol.Version, 1, "Bob", bob.token))
    val welcome = again.news()
    assertEquals(welcome.length, 1)
    assert(welcome.head.isInstanceOf[Welcome])
    assertNotEquals(welcome.head, Welcome(Protocol.Version, 1, bob.token))
    settle(hub)
    assertEquals(again.lobby.map(_.rooms.map(_.players)), Some(Vector(Vector("Ann"))))
  }

  test(
    "somebody in the lobby whose connection is lost is gone at once; a match can start without somebody who is away"
  ) {
    val hub = newHub()
    val ann = client(hub, "Ann")
    hub.disconnected(ann)
    assertEquals((hub.connections, hub.away), (0, 0))
    val (_, Vector(bob, carl)) = room(hub, "Bob", "Carl"): @unchecked
    hub.disconnected(carl)
    bob.say(Configure(RoomSettings(bots = 0, lives = 1, wins = 1, teams = 0)))
    bob.say(Start)
    assertEquals(bob.view.get.setup.get.names, Vector("Bob", "Carl"))
    // the level does not wait for Carl
    bob.say(Input(0x08))
    hub.tick()
    hub.tick()
    assert(bob.news().exists(_.isInstanceOf[Frames]))
    // Carl comes back in the middle of it, with his player
    val back = new Client(hub)
    back.say(Hello(Protocol.Version, 1, "Carl", carl.token))
    assertEquals(back.view.get.you, 1)
    assertEquals(back.view.get.problem, None)
    // somebody who comes into the room hears who is away in it
    hub.disconnected(back)
    val dora = client(hub, "Dora")
    dora.say(Enter(bob.room.get.code))
    assert(dora.news().contains(Away(Vector("Carl"))))
    // Carl closed his tab: he has no token any more. A guest comes back with the name alone,
    // from another browser too, and has the room and the player again
    bob.news()
    val other = new Client(hub)
    other.say(Hello(Protocol.Version, 1, "Carl"))
    val fresh = other.news().collectFirst { case Welcome(_, _, token) => token }
    assert(fresh.exists(token => token != 0 && token != carl.token))
    assertEquals(other.room.map(_.players), Some(Vector("Bob", "Carl", "Dora")))
    assertEquals(other.view.get.you, 1)
    assertEquals((hub.connections, hub.away), (3, 0))
    assert(bob.news().contains(Away(Vector.empty)))
    // the old token is worth nothing now, and the name is taken: no fight for the place
    val old = new Client(hub)
    old.say(Hello(Protocol.Version, 1, "Carl", carl.token))
    assertEquals(old.news(), Vector[ServerMessage](Refused("somebody has this name already")))
    assert(!other.closed)
  }

  test("a client that lost its way gets the match again, a few times") {
    val hub = newHub(2)
    val (_, Vector(ann, bob)) = room(hub, "Ann", "Bob"): @unchecked
    bob.say(Resync)
    assert(bob.news().head.isInstanceOf[Failed])
    ann.say(Start)
    for c <- Vector(ann, bob) do c.say(Input(0x08))
    for _ <- 0 until 50 do hub.tick()
    bob.news()
    for _ <- 0 until Hub.MaxResyncs do
      val old = bob.view.get
      bob.news()
      bob.say(Resync)
      val news = bob.news()
      assertEquals(news.head, MatchStart(old.setup.get, 1))
      assert(bob.view.get ne old)
      assertEquals(bob.view.get.problem, None)
      assertEquals(bob.view.get.game.get.state.hash, ann.view.get.game.get.state.hash)
      hub.tick()
      hub.tick()
    bob.news()
    bob.say(Resync)
    assertEquals(bob.news().map(_.isInstanceOf[Failed]), Vector(true))
    // the others are not concerned, and the match goes on
    assertEquals(ann.view.get.problem, None)
    ann.news()
    ann.say(Resync)
    assert(ann.news().head.isInstanceOf[MatchStart])
  }

  test("the lobby is not sent more than twice per second, whatever happens") {
    val hub = newHub()
    val ann = client(hub, "Ann")
    val bob = client(hub, "Bob")
    settle(hub)
    ann.news()
    var states = 0
    // Bob opens a room and leaves it again, all the time
    for tick <- 0 until 200 do
      bob.say(if tick % 2 == 0 then Create else Leave)
      hub.tick()
      states += ann.news().count(_.isInstanceOf[LobbyState])
    assertEquals(states, 200 / Hub.LobbyTicks)
    // and the last change is not lost
    bob.say(Create)
    settle(hub)
    assertEquals(ann.lobby.get.rooms.map(_.players), Vector(Vector("Bob")))
  }

  test(
    "a match that nobody plays is stopped after 5 minutes, and a match that never ends after its time"
  ) {
    val hub = newHub(6)
    val (code, Vector(ann, bob)) = room(hub, "Ann", "Bob"): @unchecked
    val settings = RoomSettings(bots = 0, lives = 9, wins = 9, teams = 0)
    ann.say(Configure(settings))
    ann.say(Start)
    for _ <- 0 until 3000 do hub.tick()
    // a key of a player, and the 5 minutes start again; somebody who watches does not count
    bob.say(Input(1))
    val carl = client(hub, "Carl")
    carl.say(Enter(code))
    for tick <- 0 until Hub.IdleTicks do
      if tick % 100 == 0 then carl.say(Input(1))
      hub.tick()
    assertEquals(hub.matches, 1)
    ann.news()
    hub.tick()
    assertEquals(hub.matches, 0)
    val news = ann.news()
    // the last frame, then why the match stops, then the room
    assertEquals(news.map(_.isInstanceOf[Failed]), Vector(false, true, false))
    assertEquals(
      news.last,
      RoomState(code, Vector("Ann", "Bob", "Carl"), Vector.empty, settings, false)
    )
    // the room is as before: a new match can start
    ann.say(Start)
    assertEquals(hub.matches, 1)

    // a hub whose matches are 2000 frames long at most, and players who never stop
    val random = new java.util.Random(1)
    val short = new Hub(levels, () => random.nextInt(), maxMatchTicks = 2000)
    val (_, Vector(dora, _)) = room(short, "Dora", "Eve"): @unchecked
    dora.say(Configure(settings))
    dora.say(Start)
    var ticks = 0
    while short.matches == 1 && ticks < 5000 do
      ticks += 1
      if ticks % 50 == 0 then dora.say(Input(1))
      short.tick()
    assertEquals(ticks, 2001)
    assertEquals(dora.room.map(_.playing), Some(false))
  }

  test("the replay of a match that ended is kept, and the room hears its name") {
    val random = new java.util.Random(8)
    var kept = Vector.empty[(String, Replay)]
    var told = Vector.empty[Event]
    val hub = new Hub(
      levels,
      () => random.nextInt(),
      keep = Some((id, replay) => kept :+= (id, replay)),
      tell = event => told :+= event
    )
    val (_, Vector(ann, bob)) = room(hub, "Ann", "Bob"): @unchecked
    ann.say(Configure(RoomSettings(bots = 1, lives = 1, wins = 1, teams = 0)))
    ann.say(Start)
    val keys = new scala.util.Random(2)
    var ticks = 0
    while ann.room.exists(_.playing) && ticks < 200000 do
      ticks += 1
      for c <- Vector(ann, bob) do
        if keys.nextInt(3) == 0 then
          c.say(Input(if keys.nextBoolean() then 0x08 else 1 + keys.nextInt(5)))
      hub.tick()
    assertEquals(kept.length, 1)
    val (id, replay) = kept.head
    assert(Protocol.validReplayId(id), id)
    // everybody in the room hears it once, right after the end of the match
    val news = bob.news()
    assertEquals(news.count(_.isInstanceOf[ReplaySaved]), 1)
    assertEquals(news(news.indexOf(MatchEnd) + 1), ReplaySaved(id))
    // and it is the match: the same players, the same end
    assertEquals(replay.setup.names, Vector("Ann", "Bob", "Olli"))
    assertEquals(replay.messages.last, MatchEnd)
    assertEquals(replay.verify(files.get), None)
    assertEquals(replay.levels, bob.view.get.levelIndex + 1)
    // the journal hears the end once, with the levels of the match
    val ends = told.collect { case end: Event.MatchEnded => end }
    assertEquals(ends.map(end => (end.levels, end.how)), Vector((replay.levels, "over")))
    // a match that is stopped leaves no replay
    ann.say(Start)
    ann.say(Leave)
    bob.say(Leave)
    assertEquals(kept.length, 1)
    assertEquals(told.last, Event.MatchEnded(ann.room.get.code, 0, 1, "left"))
  }

  test("the hub tells who comes and goes, and what matches are played") {
    val random = new java.util.Random(3)
    var told = Vector.empty[Event]
    def news(): Vector[Event] =
      val all = told
      told = Vector.empty
      all
    val hub = new Hub(levels, () => random.nextInt(), tell = event => told :+= event)
    val (code, Vector(ann, bob)) = room(hub, "Ann", "Bob"): @unchecked
    assertEquals(
      news(),
      Vector(
        Event.Came("Ann", false),
        Event.Came("Bob", false),
        Event.Entered("Ann", code),
        Event.Entered("Bob", code)
      )
    )
    // a match that cannot start is not a match
    ann.say(Configure(RoomSettings(bots = 0, lives = 1, wins = 1, teams = 0)))
    bob.say(Start)
    assertEquals(news(), Vector())
    assertEquals(hub.status.matches, 0)
    ann.say(Start)
    assertEquals(news(), Vector(Event.MatchStarted(code, Vector("Ann", "Bob"), 0)))
    assertEquals(hub.status.matches, 1)
    for _ <- 0 until 5 * Hub.TicksPerSecond do hub.tick()
    // Bob closes the page: the 30 seconds for which the place is kept are not time on the server
    hub.disconnected(bob)
    for _ <- 0 to Hub.GraceTicks do hub.tick()
    assertEquals(news(), Vector(Event.Went("Bob", 5)))
    // the last player leaves the match: it is over for the journal
    ann.say(Leave)
    assertEquals(news(), Vector(Event.MatchEnded(code, 35, 1, "left")))
    hub.disconnected(ann)
    assertEquals(news(), Vector(Event.Went("Ann", 35)))
    // a match whose players all close the page: the 30 seconds are not time of the match either
    val (other, Vector(carl, dora)) = room(hub, "Carl", "Dora"): @unchecked
    carl.say(Configure(RoomSettings(bots = 0, lives = 1, wins = 1, teams = 0)))
    carl.say(Start)
    for _ <- 0 until 3 * Hub.TicksPerSecond + 5 do hub.tick()
    hub.disconnected(carl)
    hub.disconnected(dora)
    news()
    for _ <- 0 to Hub.GraceTicks do hub.tick()
    assertEquals(
      news(),
      Vector(Event.Went("Carl", 3), Event.MatchEnded(other, 3, 1, "left"), Event.Went("Dora", 3))
    )
  }

  test("a room plays the level that its first player gave: the clients get its text") {
    val hub = newHub()
    val (code, Vector(ann, bob)) = room(hub, "Ann", "Bob"): @unchecked
    // only the first player, and only a level that can be played
    bob.say(SetLevel(LevelEdit.Empty))
    assertEquals(bob.news(), Vector[ServerMessage](Failed("the first player of the room decides")))
    ann.say(SetLevel("hello"))
    assertEquals(
      ann.news(),
      Vector[ServerMessage](Failed("this level cannot be played: section [info] is missing"))
    )
    val forTwo = LevelEdit.set(LevelEdit.Empty, "info", "gameMode", "R2----STDL")
    ann.say(SetLevel(forTwo))
    assertEquals(ann.news(), Vector[ServerMessage](RoomLevel("New level")))
    assertEquals(bob.news(), Vector[ServerMessage](RoomLevel("New level")))
    // somebody who comes later hears it too
    val cid = client(hub, "Cid")
    cid.say(Enter(code))
    assert(cid.news().contains(RoomLevel("New level")))
    Vector(ann, bob).foreach(_.news())
    // three people and the two bots of a new room
    ann.say(Start)
    assertEquals(
      ann.news(),
      Vector[ServerMessage](Failed("the level of the room has no place for 5 players"))
    )
    // the levels of the game again, then another level
    ann.say(SetLevel(""))
    assertEquals(bob.news(), Vector[ServerMessage](RoomLevel("")))
    ann.say(SetLevel(""))
    assertEquals(bob.news(), Vector.empty)
    val mine = LevelEdit.set(LevelEdit.Empty, "info", "name", " Mine <b> \u00e9 ")
    ann.say(SetLevel(mine))
    assertEquals(bob.news(), Vector[ServerMessage](RoomLevel("Mine <b>")))
    Vector(ann, cid).foreach(_.news())
    ann.say(Start)
    val got = bob.news()
    val at = got.indexWhere(_.isInstanceOf[LevelText])
    assertEquals(got(at), LevelText(Protocol.OwnLevel, mine))
    got(at + 1) match
      case LevelStart(0, Protocol.OwnLevel, hash, _) =>
        assertEquals(hash, new LevelFile("", mine).hash)
      case other => fail(other.toString)
    // not during a match (a second later: she gave five levels in a row)
    for _ <- 0 until Hub.AskTicks do hub.tick()
    ann.say(SetLevel(""))
    assert(ann.news().contains(Failed("a match is on")))
    for _ <- 0 until 200 do
      Vector(ann, bob, cid).foreach(_.say(Input(0x08)))
      hub.tick()
    for c <- Vector(ann, bob, cid) do
      assertEquals(c.view.get.problem, None)
      assert(c.view.get.game.get.level.name.contains("Mine"))
      assert(c.view.get.game.get.gameTime > 50)
    // somebody who comes during the match gets the text with the rest
    val dan = client(hub, "Dan")
    dan.say(Enter(code))
    assert(dan.news().contains(RoomLevel("Mine <b>")))
    assertEquals(dan.view.get.problem, None)
    assertEquals(dan.view.get.game.get.gameTime, ann.view.get.game.get.gameTime)
    // too many levels in a short time
    val (_, Vector(eve)) = room(hub, "Eve"): @unchecked
    for _ <- 0 until Hub.AskBurst do eve.say(SetLevel(LevelEdit.Empty))
    assertEquals(eve.news().count(_.isInstanceOf[RoomLevel]), Hub.AskBurst)
    eve.say(SetLevel(LevelEdit.Empty))
    assertEquals(eve.news(), Vector[ServerMessage](Failed("too many questions: wait a moment")))
  }
