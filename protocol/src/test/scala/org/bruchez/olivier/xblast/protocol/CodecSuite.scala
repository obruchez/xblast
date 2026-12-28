package org.bruchez.olivier.xblast.protocol

import scala.util.Random

class CodecSuite extends munit.FunSuite:

  private val setup = MatchSetup(
    Vector("Ann", "Bj\u00f6rn", "Zo\u00e9 2", "Bot 4", "Bot 5", "sixteen letters."),
    Vector(0, 1, 2, 3, 0, 1),
    Vector(false, false, false, true, true, false),
    lives = 9,
    wins = 1,
    recLives = true
  )

  private val clientMessages = Vector[ClientMessage](
    ClientMessage.Hello(1, 1, "Ann"),
    ClientMessage.Hello(-1, Int.MaxValue, "x"),
    ClientMessage.Hello(7, 8, "sixteen letters.", Long.MinValue),
    ClientMessage.Hello(
      1,
      1,
      "\u00c9\u00e9\u00c9\u00e9\u00c9\u00e9\u00c9\u00e9\u00c9\u00e9\u00c9\u00e9\u00c9\u00e9\u00c9\u00e9",
      -1L
    ),
    ClientMessage.Resync,
    ClientMessage.Login(1, 1, "Ann", "correct horse", true),
    ClientMessage.Login(-1, 7, "\u00c9" * 16, "\u5bc6" * 64, false),
    ClientMessage.Login(1, 1, "a", "", false),
    ClientMessage.AskStandings,
    ClientMessage.AskGames("Ann"),
    ClientMessage.ChangePassword("correct horse", "battery staple \u00e9\u20ac"),
    ClientMessage.SetLevel(""),
    ClientMessage.SetLevel("[info]\nname=Caf\u00e9\n"),
    ClientMessage.SetLevel("x" * Protocol.MaxLevelText),
    ClientMessage.Create,
    ClientMessage.Enter("ABC234"),
    ClientMessage.Leave,
    ClientMessage.Configure(RoomSettings(5, 9, 1, 3)),
    ClientMessage.Configure(RoomSettings.Default),
    ClientMessage.Start,
    ClientMessage.Input(0),
    ClientMessage.Input(0xff),
    ClientMessage.Ping(Int.MinValue),
    ClientMessage.Ping(123456)
  )

  private val serverMessages = Vector[ServerMessage](
    ServerMessage.Welcome(1, 1, 0x0123456789abcdefL),
    ServerMessage.Refused("the room is full"),
    ServerMessage.Refused(""),
    ServerMessage.MatchStart(setup, 0),
    ServerMessage.MatchStart(setup, 5),
    ServerMessage.MatchStart(setup.copy(recLives = false), -1),
    ServerMessage
      .MatchStart(MatchSetup(Vector("a", "b"), Vector(0, 0), Vector(false, true), 1, 9), 1),
    ServerMessage.Dropped(5),
    ServerMessage.LevelStart(0, "aqua", 0x8000000000000001L, -5),
    ServerMessage.LevelStart(Int.MaxValue, "x" * 64, -1L, Int.MaxValue),
    ServerMessage.Frames(1, Vector.empty),
    ServerMessage.Frames(77, Vector(0, 1, 2, 0xff, 0x80, 8)),
    ServerMessage.Check(0, 0L),
    ServerMessage.Check(4000, 0xfedcba9876543210L),
    ServerMessage.LevelEnd(255),
    ServerMessage.LevelEnd(0),
    ServerMessage.MatchEnd,
    ServerMessage.Pong(-1),
    ServerMessage.Failed("no such room"),
    ServerMessage.ReplaySaved("ABCDEFGH23"),
    ServerMessage.Signed(Standing("Ann", 1024, 3)),
    ServerMessage.Standings(Vector.empty),
    ServerMessage.Standings(Vector.tabulate(50)(i => Standing(s"p$i", 2000 - i, i))),
    ServerMessage.Ranked(Vector(RankChange("Ann", 1000, 1024), RankChange("Bob", 1000, 976))),
    ServerMessage.Ranked(Vector.empty),
    ServerMessage.Games("Ann", Vector.empty),
    ServerMessage.PasswordChanged,
    ServerMessage.RoomLevel(""),
    ServerMessage.RoomLevel("My level"),
    ServerMessage.LevelText(Protocol.OwnLevel, "[info]\nname=Caf\u00e9\n"),
    ServerMessage.LevelText(Protocol.OwnLevel, "x" * Protocol.MaxLevelText),
    ServerMessage.Games(
      "Ann",
      Vector(
        PlayedGame(1798000000L, Some("ABCDEFGH23"), 3, 2000, 1098),
        PlayedGame(0, None, 0, 0, 903)
      )
    ),
    ServerMessage.Games("Ann", Vector.fill(20)(PlayedGame(5, None, 255, Int.MaxValue, 1))),
    ServerMessage.LobbyState(Vector.empty, Vector.empty),
    ServerMessage.LobbyState(
      Vector("Ann", "Bj\u00f6rn"),
      Vector(
        RoomSummary("ABC234", Vector("Ann"), false),
        RoomSummary("ZZZZZZ", Vector.empty, true),
        RoomSummary("QRSTUV", setup.names, true)
      )
    ),
    ServerMessage.RoomState("ABC234", Vector("Ann"), Vector.empty, RoomSettings.Default, false),
    ServerMessage.Away(Vector.empty),
    ServerMessage.Away(Vector("Ann", "Watcher 3")),
    ServerMessage.RoomState(
      "ABC234",
      setup.names,
      Vector.tabulate(20)(i => s"Watcher $i"),
      RoomSettings(0, 1, 9, 2),
      true
    )
  )

  test("each message comes back from its bytes") {
    for m <- clientMessages do assertEquals(Codec.decodeClient(Codec.encode(m)), Right(m))
    for m <- serverMessages do assertEquals(Codec.decodeServer(Codec.encode(m)), Right(m))
  }

  test("a message that is cut, or that goes on, is refused") {
    for m <- clientMessages do
      val bytes = Codec.encode(m)
      for cut <- 0 until bytes.length do assert(Codec.decodeClient(bytes.take(cut)).isLeft, m)
      assert(Codec.decodeClient(bytes :+ 0.toByte).isLeft, m)
    for m <- serverMessages do
      val bytes = Codec.encode(m)
      for cut <- 0 until bytes.length do
        // a cut message can be another, shorter message of the same kind, but never this one
        assertNotEquals(Codec.decodeServer(bytes.take(cut)), Right(m))
      assert(Codec.decodeServer(bytes :+ 0.toByte).isLeft, m)
  }

  test("what a client must not send") {
    def client(bytes: Int*) = Codec.decodeClient(bytes.map(_.toByte).toArray)
    assertEquals(client(), Left("message too short"))
    assertEquals(client(0), Left("unknown message"))
    assertEquals(client(99), Left("unknown message"))
    // a name of 17 letters
    assertEquals(
      client((Seq(1, 0, 0, 0, 1, 0, 0, 0, 1, 17) ++ Seq.fill(17)(65) ++ Seq.fill(8)(0))*),
      Left("text too long")
    )
    // the longest message of a client has its place
    assert(clientMessages.map(Codec.encode(_).length).max <= Protocol.MaxClientMessage)
    // a name that says that it is longer than the message
    assertEquals(client(1, 0, 0, 0, 1, 0, 0, 0, 1, 200, 65), Left("message too short"))
    assertEquals(
      client(Seq.fill(Protocol.MaxClientMessage + 1)(2)*),
      Left("message too large")
    )
    // a login: a password that is too long, a yes or no that is neither
    val login = Seq(10, 0, 0, 0, 1, 0, 0, 0, 1, 1, 65)
    assertEquals(
      client((login ++ Seq(8) ++ Seq.fill(8)(120) ++ Seq(1))*),
      Right(ClientMessage.Login(1, 1, "A", "xxxxxxxx", true))
    )
    assertEquals(client((login ++ Seq(65) ++ Seq.fill(65)(120) ++ Seq(1))*), Left("text too long"))
    assertEquals(
      client((login ++ Seq(8) ++ Seq.fill(8)(120) ++ Seq(2))*),
      Left("not a yes or a no")
    )
    assertEquals(client((login ++ Seq(8) ++ Seq.fill(8)(120))*), Left("message too short"))
    // a name that is not a text (a broken UTF-8 sequence)
    assertEquals(
      client((Seq(1, 0, 0, 0, 1, 0, 0, 0, 1, 2, 0xc3, 0x28) ++ Seq.fill(8)(0))*),
      Left("not a text")
    )
    // a name with something of a web page in it, with a space at the end, a code of a room
    // with a letter that the codes do not have, settings that make no sense
    def hello(name: String) =
      Codec.decodeClient(
        (Seq(1, 0, 0, 0, 1, 0, 0, 0, 1, name.length) ++ name.map(_.toInt) ++ Seq.fill(8)(0))
          .map(_.toByte)
          .toArray
      )
    assertEquals(hello("Ann"), Right(ClientMessage.Hello(1, 1, "Ann")))
    for name <- Seq("<b>", "a&b", "Ann ", " Ann", "A  nn", "a\"b", "a'b", "a/b", "tab\tx", "") do
      assertEquals(hello(name), Left("wrong name"), name)
    assertEquals(client(5, 6, 65, 66, 67, 73, 51, 52), Left("wrong code"))
    assertEquals(client(5, 5, 65, 66, 67, 50, 51), Left("wrong code"))
    assertEquals(client(7, 6, 3, 3, 0), Left("wrong settings"))
    assertEquals(client(7, 2, 0, 3, 0), Left("wrong settings"))
    assertEquals(client(7, 2, 3, 3, 1), Left("wrong settings"))
    // a message of the server is not a message of a client
    assert(Codec.decodeClient(Codec.encode(ServerMessage.Check(1, 2L))).isLeft)
  }

  test("what a server must not send") {
    def server(bytes: Int*) = Codec.decodeServer(bytes.map(_.toByte).toArray)
    // frames: a count that is not the number of bytes that follow, however large it says it is
    assertEquals(server(6, 0, 0, 0, 1, 0x7f, 0xff, 0xff, 0xff, 1, 2), Left("wrong frames"))
    assertEquals(server(6, 0, 0, 0, 1, 0, 0, 0, 3, 1, 2), Left("wrong frames"))
    assertEquals(server(6, 0, 0, 0, 0, 0, 0, 0, 0), Left("wrong frames"))
    // a match of one player, of seven, with a team 4, without a name, with 0 lives
    def start(change: MatchSetup => MatchSetup) =
      val w = Codec.encode(ServerMessage.MatchStart(setup, 0))
      val wrong = change(setup)
      // the encoder does not check: it is the decoder that must refuse
      Codec.decodeServer(Codec.encode(ServerMessage.MatchStart(wrong, 0))).isLeft && w.nonEmpty
    assert(start(_.copy(teams = setup.teams.updated(0, 4))))
    assert(start(_.copy(names = setup.names.updated(2, ""))))
    assert(start(_.copy(lives = 0)))
    assert(start(_.copy(wins = 10)))
    assertEquals(server(3, 1, 1, 65, 0, 0, 3, 3, 0, 0), Left("wrong number of players"))
    assertEquals(server(3, 7), Left("wrong number of players"))
    // a player that is not in the match
    val two = MatchSetup(Vector("a", "b"), Vector(0, 0), Vector(false, false), 3, 3)
    val bytes = Codec.encode(ServerMessage.MatchStart(two, 1))
    bytes(bytes.length - 1) = 2
    assertEquals(Codec.decodeServer(bytes), Left("wrong player"))
    assertEquals(server(4, 6), Left("wrong player"))
    // a ranking list with too many lines, a ranking below zero, a name that is not one
    assertEquals(server(16, 51), Left("too many lines"))
    assertEquals(server(15, 1, 65, 255, 255, 255, 255, 0, 0, 0, 0), Left("wrong number"))
    assertEquals(server(15, 1, 60, 0, 0, 0, 1, 0, 0, 0, 0), Left("wrong name"))
    assertEquals(server(17, 7), Left("too many players"))
    // the games of a player: too many, and a replay whose name could be a path
    assertEquals(server(18, 1, 65, 21), Left("too many games"))
    // the text of a level: its length is checked before anything is read
    assertEquals(server(20, 1, 43, 0, 0, 0x40, 1), Left("text too long"))
    assertEquals(server(20, 1, 43, 0x7f, 0xff, 0xff, 0xff), Left("text too long"))
    assertEquals(server(20, 1, 43, 0xff, 0xff, 0xff, 0xff), Left("text too long"))
    assertEquals(server(20, 1, 43, 0, 0, 0, 5, 65), Left("message too short"))
    intercept[IllegalArgumentException](Codec.encode(ClientMessage.SetLevel("\u20ac")))
    intercept[IllegalArgumentException] {
      Codec.encode(ClientMessage.SetLevel("x" * (Protocol.MaxLevelText + 1)))
    }
    assertEquals(
      server((Seq(18, 1, 65, 1) ++ Seq.fill(8)(0) ++ Seq(3, 46, 46, 47))*),
      Left("wrong replay")
    )
    // a replay whose name could be a path
    assertEquals(server((Seq(14, 10) ++ "../../etc/".map(_.toInt))*), Left("wrong replay"))
    // a room with seven players
    val room = Codec.encode(
      ServerMessage.RoomState(
        "ABC234",
        Vector.fill(6)("a"),
        Vector.empty,
        RoomSettings.Default,
        false
      )
    )
    assert(Codec.decodeServer(room).isRight)
    room(8) = 7
    assert(Codec.decodeServer(room).isLeft)
    assertEquals(
      server(5, 0xff, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0),
      Left("wrong level number")
    )
  }

  test("random bytes: never an exception, and what is accepted is exactly what is written") {
    val random = new Random(20261223)
    var accepted = 0
    for _ <- 0 until 30000 do
      val bytes = new Array[Byte](random.nextInt(40))
      random.nextBytes(bytes)
      // most random messages have an unknown tag: give half of them a real one
      if bytes.nonEmpty && random.nextBoolean() then bytes(0) = (1 + random.nextInt(21)).toByte
      Codec.decodeClient(bytes).foreach { m =>
        accepted += 1
        assertEquals(Codec.encode(m).toSeq, bytes.toSeq)
      }
      Codec.decodeServer(bytes).foreach { m =>
        accepted += 1
        assertEquals(Codec.encode(m).toSeq, bytes.toSeq)
      }
    assert(accepted > 100, accepted)
  }
