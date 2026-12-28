package org.bruchez.olivier.xblast.server

import scala.collection.mutable

import org.bruchez.olivier.xblast.protocol.*
import org.bruchez.olivier.xblast.sim.ReferenceData

/** The hub with accounts: logins, and matches that count for the ranking. No network, and the
  * accounts answer when the test says so.
  */
class AccountsSuite extends munit.FunSuite:

  import ClientMessage.*
  import ServerMessage.*

  private val files: Map[String, LevelFile] =
    ReferenceData.levels.map((name, text) => name -> new LevelFile(name, text))
  private val levels = new LevelSet(files)
  private val password = "correct horse"

  /** The accounts of a store in memory. With `hold`, the answers wait for `release`. */
  private final class TestAccounts extends Accounts:
    val store = new AccountStore(":memory:", () => 1000000L, cost = Passwords.Cost(64, 1))
    var hold = false
    private val held = mutable.Queue.empty[() => Unit]
    private def later(answer: () => Unit): Unit = if hold then held.enqueue(answer) else answer()
    def release(): Unit = while held.nonEmpty do held.dequeue()()

    def registered(name: String): Boolean = store.names(AccountStore.key(name))
    def login(name: String, password: String, create: Boolean)(
        answer: Either[String, Account] => Unit
    ): Unit =
      val result = if create then store.register(name, password) else store.login(name, password)
      later(() => answer(result))
    def changePassword(name: String, old: String, fresh: String)(
        answer: Option[String] => Unit
    ): Unit =
      val problem = store.changePassword(name, old, fresh)
      later(() => answer(problem))
    def record(players: Vector[(Long, Int)], replay: Option[String], levels: Int)(
        answer: Vector[RankChange] => Unit
    ): Unit =
      val changes = store.record(players, replay, levels)
      later(() => answer(changes))
    def standings(limit: Int)(answer: Vector[Standing] => Unit): Unit =
      val list = store.standings(limit)
      later(() => answer(list))
    def games(name: String, limit: Int)(answer: Vector[PlayedGame] => Unit): Unit =
      val list = store.games(name, limit)
      later(() => answer(list))

  private final class Fixture(seed: Int = 1):
    val accounts = new TestAccounts
    private val random = new java.util.Random(seed)
    val hub = new Hub(levels, () => random.nextInt(), accounts = Some(accounts))

  /** A client: it keeps what the server sends, and follows the matches like a real one. */
  private final class Client(hub: Hub) extends Connection:
    private val got = mutable.ArrayBuffer.empty[ServerMessage]
    var closed = false
    var room: Option[RoomState] = None
    var view: Option[MatchView] = None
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
        case _: LobbyState => ()
        case m             => view.foreach(_.receive(m))
    def close(): Unit = closed = true
    def say(message: ClientMessage): Unit = hub.received(this, Codec.encode(message))
    def news(): Vector[ServerMessage] =
      val all = got.toVector
      got.clear()
      all

    /** The levels that this player won in the match, as far as the client saw it. */
    def wins: Int =
      val mine =
        for
          v <- view
          game <- v.game
          if v.you >= 0
        yield game.players(v.you).victories
      mine.getOrElse(0)

    hub.connected(this)

  private def login(hub: Hub, name: String, create: Boolean): Client =
    val c = new Client(hub)
    c.say(Login(Protocol.Version, 1, name, password, create))
    c

  /** A new account, logged in. */
  private def member(hub: Hub, name: String): Client =
    val c = login(hub, name, true)
    c.news() match
      case Vector(_: Welcome, Signed(Standing(`name`, 1000, 0))) => ()
      case other                                                 => fail(s"no welcome: $other")
    c

  private def guest(hub: Hub, name: String): Client =
    val c = new Client(hub)
    c.say(Hello(Protocol.Version, 1, name))
    c

  /** A room with these clients, a match with these settings, played to its end; then everybody
    * leaves the room.
    */
  private def play(hub: Hub, settings: RoomSettings, clients: Client*)(
      during: Int => Unit,
      level: Option[String] = None
  ): Unit =
    clients.head.say(Create)
    val code = clients.head.room.get.code
    clients.tail.foreach(_.say(Enter(code)))
    clients.head.say(Configure(settings))
    level.foreach(text => clients.head.say(SetLevel(text)))
    clients.head.say(Start)
    assert(clients.head.room.exists(_.playing))
    val keys = new scala.util.Random(2)
    var ticks = 0
    while clients.head.room.exists(_.playing) && ticks < 200000 do
      ticks += 1
      during(ticks)
      for c <- clients if !c.closed do
        if keys.nextInt(3) == 0 then
          c.say(Input(if keys.nextBoolean() then 0x08 else 1 + keys.nextInt(5)))
      hub.tick()
    assert(!clients.head.room.exists(_.playing), "the match does not end")
    clients.foreach(_.say(Leave))

  private def ranked(news: Vector[ServerMessage]): Option[Vector[RankChange]] =
    news.collectFirst { case Ranked(changes) => changes }

  test("an account is made, and its password opens it later") {
    val f = new Fixture
    val ann = member(f.hub, "Ann")
    f.hub.tick()
    assertEquals(ann.news(), Vector[ServerMessage](LobbyState(Vector("Ann"), Vector.empty)))
    // a guest cannot take the name, with any case of its letters
    val fake = guest(f.hub, "ANN")
    assertEquals(fake.news(), Vector[ServerMessage](Refused("somebody has this name already")))
    assert(fake.closed)
    f.hub.disconnected(ann)
    val again = guest(f.hub, "ann")
    assertEquals(
      again.news(),
      Vector[ServerMessage](Refused("this name has an account: log in with its password"))
    )
    // the name is written the way the account has it
    val back = new Client(f.hub)
    back.say(Login(Protocol.Version, 1, "ANN", password, false))
    back.news() match
      case Vector(_: Welcome, Signed(Standing("Ann", 1000, 0))) => ()
      case other                                                => fail(other.toString)
    assertEquals(f.hub.connections, 1)
  }

  test("what is not a login") {
    val f = new Fixture
    member(f.hub, "Ann")
    def refused(c: Client, why: String): Unit =
      assertEquals(c.news(), Vector[ServerMessage](Refused(why)))
      assert(c.closed)
    val wrong = new Client(f.hub)
    wrong.say(Login(Protocol.Version, 1, "Ann", "wrong horse", false))
    refused(wrong, "wrong name or password")
    refused(login(f.hub, "Bob", false), "wrong name or password")
    // the name of somebody who is here, of an account, of a bot
    refused(login(f.hub, "ann", true), "somebody has this name already")
    refused(login(f.hub, "Olli", true), "somebody has this name already")
    val short = new Client(f.hub)
    short.say(Login(Protocol.Version, 1, "Bob", "short", true))
    refused(short, "the password must have 8 to 64 characters")
    val old = new Client(f.hub)
    old.say(Login(Protocol.Version + 1, 1, "Bob", password, true))
    refused(old, "another version of the game: load the page again")
    // a login after the first message
    val late = guest(f.hub, "Cid")
    late.news()
    late.say(Login(Protocol.Version, 1, "Cid", password, true))
    refused(late, "a message at the wrong time")
    assertEquals(f.accounts.store.names, Set("ann"))
    assertEquals(f.hub.connections, 1)
    // a hub without accounts
    val plain = new Hub(levels, () => 4)
    refused(login(plain, "Ann", true), "this server has no accounts")
    val asks = guest(plain, "Dan")
    asks.news()
    asks.say(AskStandings)
    assertEquals(asks.news(), Vector[ServerMessage](Failed("this server has no accounts")))
  }

  test("the same account from another place takes the place of the first one") {
    val f = new Fixture
    val first = member(f.hub, "Ann")
    first.say(Create)
    val code = first.room.get.code
    first.news()
    val second = login(f.hub, "Ann", false)
    assert(first.closed)
    second.news() match
      case Vector(
            _: Welcome,
            Signed(Standing("Ann", 1000, 0)),
            RoomState(`code`, players, _, _, _),
            Away(Vector())
          ) =>
        assertEquals(players, Vector("Ann"))
      case other => fail(other.toString)
    assertEquals(f.hub.connections, 1)
    assertEquals(f.hub.roomCount, 1)
    // her connection is lost: the place of an account wants the password, the name is not enough
    f.hub.disconnected(second)
    assertEquals(
      guest(f.hub, "Ann").news(),
      Vector[ServerMessage](Refused("somebody has this name already"))
    )
    val third = login(f.hub, "Ann", false)
    assert(third.news().exists { case RoomState(`code`, _, _, _, _) => true; case _ => false })
  }

  test("a match between two accounts counts for their ranking; bots and guests are not in it") {
    val f = new Fixture
    val ann = member(f.hub, "Ann")
    val bob = member(f.hub, "Bob")
    val cid = guest(f.hub, "Cid")
    val settings = RoomSettings(bots = 1, lives = 1, wins = 2, teams = 0)
    // a match where only the bot and the guest win levels does not count: play until one counts
    var news = Vector.empty[ServerMessage]
    var matches = 0
    while ranked(news).isEmpty && matches < 20 do
      matches += 1
      play(f.hub, settings, ann, bob, cid)(_ => ())
      news = ann.news()
      assertEquals(ranked(news).nonEmpty, ann.wins + bob.wins > 0)
      assertEquals(f.accounts.store.games("Ann", 10).length, ranked(news).size)
    val Some(changes) = ranked(news): @unchecked
    assertEquals(changes.map(_.name), Vector("Ann", "Bob"))
    assertEquals(changes.map(_.before), Vector(1000, 1000))
    // what one wins, the other loses
    assert(math.abs(changes.map(_.after).sum - 2000) <= 1, changes)
    assertEquals(changes(0).after > 1000, ann.wins > bob.wins)
    // everybody in the room hears it; the two players hear their new ranking
    assert(cid.news().contains(Ranked(changes)))
    assert(news.contains(Signed(Standing("Ann", changes(0).after, 1))))
    assert(bob.news().contains(Signed(Standing("Bob", changes(1).after, 1))))
    assert(!news.exists { case Signed(Standing("Bob", _, _)) => true; case _ => false })
    // the ranking list, for anybody who asks
    cid.say(AskStandings)
    val list = cid.news().collectFirst { case Standings(list) => list }.get
    assertEquals(list.map(_.games), Vector(1, 1))
    assertEquals(list.map(_.points), changes.map(_.after).sorted.reverse)
    assertEquals(list.map(_.name).toSet, Set("Ann", "Bob"))
    // the games of a player, for anybody who asks
    cid.say(AskGames("ann"))
    cid.news() match
      case Vector(Games("ann", Vector(PlayedGame(1000000L, None, wins, _, after)))) =>
        assertEquals(wins, ann.wins)
        assertEquals(after, changes(0).after)
      case other => fail(other.toString)
    cid.say(AskGames("Nobody"))
    assertEquals(cid.news(), Vector[ServerMessage](Games("Nobody", Vector.empty)))
    // a few questions at once, then one per second
    for _ <- 0 until 2 do cid.say(AskStandings)
    assertEquals(cid.news().count(_.isInstanceOf[Standings]), 2)
    cid.say(AskStandings)
    assertEquals(cid.news(), Vector[ServerMessage](Failed("too many questions: wait a moment")))
    for _ <- 0 until Hub.AskTicks do f.hub.tick()
    cid.say(AskGames("Bob"))
    assert(cid.news().exists(_.isInstanceOf[Games]))
  }

  test("a match with one account, or that is stopped, does not count") {
    val f = new Fixture
    val ann = member(f.hub, "Ann")
    val cid = guest(f.hub, "Cid")
    cid.news()
    play(f.hub, RoomSettings(bots = 1, lives = 1, wins = 1, teams = 0), ann, cid)(_ => ())
    assert(!ann.news().exists(_.isInstanceOf[Ranked]))
    assertEquals(f.accounts.store.games("Ann", 10), Vector.empty)
    // two accounts, and everybody leaves before the end
    val bob = member(f.hub, "Bob")
    ann.say(Leave)
    cid.say(Leave)
    ann.say(Create)
    bob.say(Enter(ann.room.get.code))
    ann.say(Start)
    for _ <- 0 until 400 do f.hub.tick()
    ann.say(Leave)
    bob.say(Leave)
    for _ <- 0 until 400 do f.hub.tick()
    assertEquals(f.accounts.store.games("Ann", 10), Vector.empty)
    assertEquals(f.accounts.store.standings(10).map(_.points), Vector(1000, 1000))
  }

  test("somebody who leaves a match before its end gets nothing from it") {
    var left = 0
    var counted = 0
    for seed <- 1 to 6 do
      val f = new Fixture(seed)
      val ann = member(f.hub, "Ann")
      val bob = member(f.hub, "Bob")
      var gone = false
      // Bob wins a level, and leaves with it
      play(f.hub, RoomSettings(bots = 0, lives = 1, wins = 3, teams = 0), ann, bob) { _ =>
        if !gone && bob.wins >= 1 then
          gone = true
          bob.say(Leave)
      }
      if gone then
        left += 1
        ranked(ann.news()) match
          // Ann won a level too, and stayed: all the points are hers
          case Some(changes) =>
            counted += 1
            assert(ann.wins > 0)
            assertEquals(
              changes,
              Vector(RankChange("Ann", 1000, 1098), RankChange("Bob", 1000, 903))
            )
          // nobody who stayed won a level: the match does not count
          case None =>
            assertEquals(ann.wins, 0)
            assertEquals(f.accounts.store.games("Bob", 10), Vector.empty)
    assert(left > 0)
    assert(counted > 0 && counted < left, (counted, left))
  }

  test("an answer of the accounts that comes late") {
    val f = new Fixture
    f.accounts.hold = true
    // the client is gone when the answer comes
    val gone = login(f.hub, "Ann", true)
    f.hub.disconnected(gone)
    // while an account is being made, its name is not free, and its client must wait
    val bob = login(f.hub, "Bob", true)
    val fake = guest(f.hub, "bob")
    assertEquals(fake.news(), Vector[ServerMessage](Refused("somebody has this name already")))
    val twice = login(f.hub, "Cid", true)
    twice.say(Login(Protocol.Version, 1, "Cid", password, true))
    assertEquals(twice.news(), Vector[ServerMessage](Refused("a message at the wrong time")))
    assertEquals(bob.news(), Vector.empty)
    f.accounts.release()
    bob.news() match
      case Vector(_: Welcome, Signed(Standing("Bob", 1000, 0))) => ()
      case other                                                => fail(other.toString)
    assertEquals(gone.news(), Vector.empty)
    assertEquals(f.hub.connections, 1)
    // the accounts were made all the same: the names are taken
    assertEquals(f.accounts.store.names, Set("ann", "bob", "cid"))
    // a client that waits too long for its answer is closed, like one that says nothing
    val slow = login(f.hub, "Dan", true)
    for _ <- 0 to Hub.HelloTicks do f.hub.tick()
    assert(slow.closed)
    f.accounts.release()
    assertEquals(f.hub.connections, 1)
    // the ranking of a match comes when the room is gone: nothing is sent, nothing breaks
    f.accounts.hold = false
    val ann = login(f.hub, "Ann", false)
    ann.news()
    bob.news()
    f.accounts.hold = true
    play(f.hub, RoomSettings(bots = 0, lives = 1, wins = 1, teams = 0), ann, bob)(_ => ())
    ann.say(Leave)
    bob.say(Leave)
    ann.news()
    f.accounts.release()
    assert(!ann.news().exists(_.isInstanceOf[Ranked]))
    assertEquals(f.accounts.store.games("Ann", 10).length, 1)
  }

  test("a match on a level that a player made does not count") {
    val f = new Fixture
    val ann = member(f.hub, "Ann")
    val bob = member(f.hub, "Bob")
    val settings = RoomSettings(bots = 0, lives = 1, wins = 1, teams = 0)
    play(f.hub, settings, ann, bob)(_ => (), Some(org.bruchez.olivier.xblast.sim.LevelEdit.Empty))
    val news = ann.news()
    assert(news.exists(_.isInstanceOf[LevelText]))
    assert(news.contains(MatchEnd))
    assert(!news.exists(_.isInstanceOf[Ranked]))
    assertEquals(f.accounts.store.games("Ann", 10), Vector.empty)
    assertEquals(f.accounts.store.standings(10).map(_.points), Vector(1000, 1000))
  }

  test("a player with an account takes another password") {
    val f = new Fixture
    val ann = member(f.hub, "Ann")
    val fresh = "another password"
    // a guest has no password
    val cid = guest(f.hub, "Cid")
    cid.news()
    cid.say(ChangePassword(password, fresh))
    assertEquals(
      cid.news(),
      Vector[ServerMessage](Failed("only a player with an account has a password"))
    )
    ann.news()
    // the password of now must be right, and the new one must be a password
    ann.say(ChangePassword("not the password", fresh))
    assertEquals(ann.news(), Vector[ServerMessage](Failed(AccountStore.WrongLogin)))
    for _ <- 0 until Hub.AskTicks * Hub.AskBurst do f.hub.tick()
    ann.news()
    ann.say(ChangePassword(password, "short"))
    assert(ann.news().exists(_.isInstanceOf[Failed]))
    for _ <- 0 until Hub.AskTicks * Hub.AskBurst do f.hub.tick()
    ann.news()
    ann.say(ChangePassword(password, fresh))
    assertEquals(ann.news(), Vector[ServerMessage](PasswordChanged))
    // not again at once
    ann.say(ChangePassword(fresh, password))
    assertEquals(ann.news(), Vector[ServerMessage](Failed("too many questions: wait a moment")))
    assert(f.accounts.store.login("Ann", fresh).isRight)
    assert(f.accounts.store.login("Ann", password).isLeft)
    assert(!ann.closed)
  }

  test("the numbers for the log of the server") {
    val f = new Fixture
    assertEquals(f.hub.status, Hub.Status(0, 0, 0, 0, 0, 0))
    val ann = member(f.hub, "Ann")
    val bea = member(f.hub, "Bea")
    // the name is taken: a login that is refused
    val other = login(f.hub, "Ann", true)
    assert(other.closed)
    assertEquals(f.hub.status, Hub.Status(2, 0, 0, 0, 2, 1))
    play(f.hub, RoomSettings(bots = 0, lives = 1, wins = 1, teams = 0), ann, bea)(_ => ())
    assertEquals(f.hub.status, Hub.Status(2, 0, 0, 1, 2, 1))
    assertEquals(
      NetServer.statusLine(f.hub.status, 7),
      "now: 2 connections, 0 rooms, 0 matches; since the start: 1 matches, 2 new accounts, " +
        "1 logins refused, 7 connections refused"
    )
  }
