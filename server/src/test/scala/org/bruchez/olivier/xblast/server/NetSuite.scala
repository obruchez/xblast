package org.bruchez.olivier.xblast.server

import java.io.ByteArrayOutputStream
import java.net.URI
import java.net.http.{HttpClient, HttpRequest, HttpResponse, WebSocket}
import java.nio.ByteBuffer
import java.nio.file.Files
import java.util.concurrent.{CompletableFuture, CompletionStage, LinkedBlockingQueue, TimeUnit}
import scala.concurrent.duration.*

import org.bruchez.olivier.xblast.protocol.*
import org.bruchez.olivier.xblast.sim.ReferenceData

/** The server with its network, on a free port of this machine, and real WebSocket clients. */
class NetSuite extends munit.FunSuite:

  import ClientMessage.*
  import ServerMessage.*

  override val munitTimeout: Duration = 3.minutes

  private val files: Map[String, LevelFile] =
    ReferenceData.levels.map((name, text) => name -> new LevelFile(name, text))

  private val http = HttpClient.newHttpClient()

  /** A server whose frames take 1 millisecond: a match is over in a few seconds. */
  private def withServer(
      origins: Set[String] = Set.empty,
      proxied: Boolean = false,
      perAddress: Int = 16,
      newPerMinute: Int = 1000,
      idleMillis: Int = NetServer.IdleSeconds * 1000
  )(test: NetServer => Unit): Unit =
    val web = Files.createTempDirectory("xblast-web")
    Files.writeString(web.resolve("index.html"), "the page")
    Files.createDirectory(web.resolve("sub"))
    val random = new java.util.Random(7)
    val store = new ReplayStore(Files.createTempDirectory("xblast-replays"))
    // the accounts answer in the thread of the hub, which the network server has
    var post: Runnable => Unit = _.run()
    val accounts = new AccountService(
      new AccountStore(
        Files.createTempDirectory("xblast-accounts").resolve("accounts.db").toString,
        () => System.currentTimeMillis / 1000,
        cost = Passwords.Cost(64, 1)
      ),
      task => post(task)
    )
    val hub = new Hub(
      new LevelSet(files),
      () => random.nextInt(),
      keep = Some(store.save),
      accounts = Some(accounts)
    )
    val net = new NetServer(
      hub,
      NetServer.Config(
        port = 0,
        origins = origins,
        web = Some(web),
        tickMillis = 1,
        replays = Some(store),
        proxied = proxied,
        perAddress = perAddress,
        newPerMinute = newPerMinute,
        idleMillis = idleMillis
      )
    )
    post = net.post
    net.start()
    try test(net)
    finally
      net.stop()
      accounts.close()

  /** A client: what the server sends waits in a queue.
    * @param deaf
    *   the client reads nothing: it does not answer the pings of the server
    */
  private final class Client(
      net: NetServer,
      origin: Option[String] = None,
      forwarded: Option[String] = None,
      deaf: Boolean = false
  ) extends WebSocket.Listener:
    private val queue = new LinkedBlockingQueue[ServerMessage]
    private val parts = new ByteArrayOutputStream
    val closed = new CompletableFuture[Int]

    override def onOpen(socket: WebSocket): Unit = if !deaf then socket.request(1)

    override def onBinary(socket: WebSocket, data: ByteBuffer, last: Boolean): CompletionStage[?] =
      val bytes = new Array[Byte](data.remaining)
      data.get(bytes)
      parts.write(bytes)
      if last then
        queue.add(
          Codec.decodeServer(parts.toByteArray).fold(e => throw new AssertionError(e), identity)
        )
        parts.reset()
      socket.request(1)
      null

    override def onClose(socket: WebSocket, status: Int, reason: String): CompletionStage[?] =
      closed.complete(status)
      null

    override def onError(socket: WebSocket, error: Throwable): Unit =
      closed.completeExceptionally(error)

    private val socket: WebSocket =
      val builder = http.newWebSocketBuilder()
      origin.foreach(builder.header("Origin", _))
      forwarded.foreach(builder.header("X-Forwarded-For", _))
      builder
        .buildAsync(URI.create(s"ws://127.0.0.1:${net.port}/ws"), this)
        .get(10, TimeUnit.SECONDS)

    def say(message: ClientMessage): Unit = bytes(Codec.encode(message))
    def bytes(all: Array[Byte]): Unit =
      socket.sendBinary(ByteBuffer.wrap(all), true).get(10, TimeUnit.SECONDS)
    def text(s: String): Unit = socket.sendText(s, true).get(10, TimeUnit.SECONDS)

    def next(): ServerMessage =
      val message = queue.poll(20, TimeUnit.SECONDS)
      assert(message != null, "the server says nothing")
      message

    /** Reads until a message of this kind comes. */
    def until[A](pick: PartialFunction[ServerMessage, A]): A =
      Iterator.continually(next()).collectFirst(pick).get

    /** The connection is cut, without a word. */
    def cut(): Unit = socket.abort()

    def status(): Int = closed.get(20, TimeUnit.SECONDS)
    def leave(): Unit = socket.sendClose(WebSocket.NORMAL_CLOSURE, "").get(10, TimeUnit.SECONDS)

  /** Waits until the hub has this many connections. */
  private def connections(net: NetServer, wanted: Int): Unit =
    val end = System.nanoTime + 10.seconds.toNanos
    while net.counts()._1 != wanted && System.nanoTime < end do Thread.sleep(10)
    assertEquals(net.counts()._1, wanted)

  test("two clients play a whole match over the network") {
    withServer() { net =>
      val ann = new Client(net)
      val bob = new Client(net)
      ann.say(Hello(Protocol.Version, 1, "Ann"))
      bob.say(Hello(Protocol.Version, 1, "Bob"))
      assert(ann.next().isInstanceOf[Welcome])
      assert(bob.next().isInstanceOf[Welcome])
      ann.say(Create)
      val code = ann.until { case RoomState(code, _, _, _, _) => code }
      bob.say(Enter(code))
      bob.until { case RoomState(_, players, _, _, _) if players.length == 2 => () }
      ann.say(Configure(RoomSettings(bots = 1, lives = 1, wins = 1, teams = 0)))
      ann.say(Start)

      // each client in its own thread: it follows the match, and presses keys all the time
      val saved = new java.util.concurrent.ConcurrentLinkedQueue[String]
      def play(client: Client, seed: Int): CompletableFuture[MatchView] =
        CompletableFuture.supplyAsync { () =>
          val keys = new scala.util.Random(seed)
          val view = new MatchView(files.get)
          var back = false
          var frames = 0
          while !back do
            client.next() match
              case RoomState(_, _, _, _, false) if view.phase == MatchPhase.Over => back = true
              case _: LobbyState | _: RoomState                                  => ()
              case ReplaySaved(id)                                               => saved.add(id)
              case message                                                       =>
                view.receive(message)
                assertEquals(view.problem, None)
                message match
                  case _: LevelStart => client.say(Input(0x08))
                  case _: Frames     =>
                    frames += 1
                    if frames % 3 == 0 then
                      client.say(Input(keys.nextInt(8) match
                        case d if d < 5 => 1 + d
                        case _          => 0x08))
                  case _ => ()
          view
        }
      val views = Vector(play(ann, 1), play(bob, 2)).map(_.get(150, TimeUnit.SECONDS))
      for view <- views do
        assertEquals(view.phase, MatchPhase.Over)
        assertEquals(view.setup.map(_.names), Some(Vector("Ann", "Bob", "Olli")))
        assertEquals(view.game.get.state.hash, views.head.game.get.state.hash)
      assertEquals(views.map(_.you), Vector(0, 1))
      assert(views.head.game.get.gameTime > 20)
      assertEquals(net.counts(), (2, 1, 0))
      // the replay of the match: both heard its name, and the server gives the file out
      assertEquals(saved.size, 2)
      val id = saved.peek()
      assert(saved.stream.allMatch(_ == id))
      def get(path: String): HttpResponse[Array[Byte]] =
        val request =
          HttpRequest.newBuilder(URI.create(s"http://127.0.0.1:${net.port}$path")).build()
        http.send(request, HttpResponse.BodyHandlers.ofByteArray())
      // before connecting, a visitor can ask how many people and rooms there are: numbers only
      def now(): String = new String(get("/now").body, "UTF-8")
      val soon = System.nanoTime + 10.seconds.toNanos
      val expected = """{"players":2,"rooms":1,"waiting":1}"""
      while now() != expected && System.nanoTime < soon do Thread.sleep(20)
      assertEquals(now(), expected)
      assertEquals(get("/now").headers.firstValue("Content-Type").orElse(""), "application/json")
      assertEquals(get("/now/").statusCode, 404)
      // (the file is written in another thread: it can take a moment)
      val end = System.nanoTime + 10.seconds.toNanos
      while get(s"/replay/$id").statusCode != 200 && System.nanoTime < end do Thread.sleep(20)
      val response = get(s"/replay/$id")
      assertEquals(response.statusCode, 200)
      assertEquals(
        response.headers.firstValue("Content-Type").orElse(""),
        "application/octet-stream"
      )
      val replay = Replay.read(response.body).fold(e => fail(e), identity)
      assertEquals(replay.setup.names, Vector("Ann", "Bob", "Olli"))
      assertEquals(replay.verify(files.get), None)
      assertEquals(get("/replay/AAAAAAAAAA").statusCode, 404)
      assertEquals(get("/replay/").statusCode, 404)
      assertEquals(get(s"/replay/$id/").statusCode, 404)
      assertEquals(get("/replay/..%2f..%2fetc%2fpasswd").statusCode / 100, 4)
      val post = HttpRequest
        .newBuilder(URI.create(s"http://127.0.0.1:${net.port}/replay/$id"))
        .POST(HttpRequest.BodyPublishers.noBody())
        .build()
      assertEquals(http.send(post, HttpResponse.BodyHandlers.discarding()).statusCode, 404)
      // they leave the room, then the server: nothing is left in the hub
      ann.say(Leave)
      bob.say(Leave)
      ann.leave()
      bob.leave()
      connections(net, 0)
      assertEquals(net.counts(), (0, 0, 0))
    }
  }

  test("a client whose connection is cut comes back to its room with its token") {
    withServer() { net =>
      val ann = new Client(net)
      ann.say(Hello(Protocol.Version, 1, "Ann"))
      val token = ann.until { case Welcome(_, _, token) => token }
      ann.say(Create)
      val code = ann.until { case RoomState(code, _, _, _, _) => code }
      ann.say(Start)
      ann.until { case _: LevelStart => () }
      ann.cut()
      val end = System.nanoTime + 10.seconds.toNanos
      while net.counts()._1 != 0 && System.nanoTime < end do Thread.sleep(10)
      // the connection is gone, the room and its match are still there
      assertEquals(net.counts(), (0, 1, 1))
      val back = new Client(net)
      back.say(Hello(Protocol.Version, 1, "Ann", token))
      assertEquals(back.next(), Welcome(Protocol.Version, 1, token))
      assertEquals(
        back.until { case RoomState(c, players, _, _, playing) => (c, players, playing) },
        (code, Vector("Ann"), true)
      )
      val view = new MatchView(files.get)
      view.receive(back.until { case m: MatchStart => m })
      assertEquals(view.you, 0)
      // the match from its start, then the frames of now
      while view.game.forall(_.gameTime < 40) do
        view.receive(back.next())
        assertEquals(view.problem, None)
      back.leave()
      connections(net, 0)
    }
  }

  test("what the network refuses") {
    withServer() { net =>
      // a text message
      val text = new Client(net)
      text.text("hello")
      assertEquals(text.status(), 1003)
      // a message that is too long for a client
      val long = new Client(net)
      long.bytes(new Array[Byte](Protocol.MaxClientMessage + 1))
      assertEquals(long.status(), 1009)
      // bytes that are no message: the hub says why, then the connection is closed
      val wrong = new Client(net)
      wrong.bytes(Array[Byte](99))
      assert(wrong.next().isInstanceOf[Refused])
      assertEquals(wrong.status(), 1008)
      // the longest message is fine
      val fine = new Client(net)
      fine.say(Hello(Protocol.Version, 1, "sixteen letters."))
      assert(fine.next().isInstanceOf[Welcome])
      // a client that sends much too fast
      val fast = new Client(net)
      fast.say(Hello(Protocol.Version, 1, "Fast"))
      try for i <- 0 until 2000 do fast.say(Ping(i))
      catch case _: Exception => () // the connection can be closed before the last one is sent
      assertEquals(fast.status(), 1008)
      connections(net, 1)
    }
  }

  test("only the pages of the sites that are allowed can connect") {
    withServer(origins = Set("https://xblast.example")) { net =>
      val good = new Client(net, Some("https://xblast.example"))
      good.say(Hello(Protocol.Version, 1, "Ann"))
      assert(good.next().isInstanceOf[Welcome])
      intercept[Exception](new Client(net, Some("https://other.example")))
      intercept[Exception](new Client(net))
      connections(net, 1)
    }
  }

  test("the files of the browser client, and nothing else") {
    withServer() { net =>
      def get(path: String): (Int, String) =
        val request =
          HttpRequest.newBuilder(URI.create(s"http://127.0.0.1:${net.port}$path")).build()
        val response = http.send(request, HttpResponse.BodyHandlers.ofString())
        (response.statusCode, response.body)
      assertEquals(get("/index.html"), (200, "the page"))
      assertEquals(get("/"), (200, "the page"))
      assertEquals(get("/no-such-file")._1, 404)
      // no list of a directory, nothing outside the directory, no version of the server
      assert(Set(403, 404).contains(get("/sub/")._1))
      assert(Set(400, 404).contains(get("/%2e%2e/%2e%2e/etc/passwd")._1))
      assert(Set(400, 404).contains(get("/..%2f..%2fetc%2fpasswd")._1))
      val request = HttpRequest.newBuilder(URI.create(s"http://127.0.0.1:${net.port}/")).build()
      assertEquals(
        http
          .send(request, HttpResponse.BodyHandlers.discarding())
          .headers
          .firstValue("Server")
          .isPresent,
        false
      )
      // a plain request at the address of the WebSocket is not a connection
      assert(get("/ws")._1 >= 400)
      // what a browser may do with a page of this server, also with a page that is not there
      for path <- Vector("/", "/no-such-file", "/replay/ABCDEFGH23") do
        val headers = http
          .send(
            HttpRequest.newBuilder(URI.create(s"http://127.0.0.1:${net.port}$path")).build(),
            HttpResponse.BodyHandlers.discarding()
          )
          .headers
        def value(name: String): String = headers.firstValue(name).orElse("")
        assertEquals(value("Content-Security-Policy"), NetServer.ContentPolicy, path)
        assertEquals(value("X-Content-Type-Options"), "nosniff", path)
        assertEquals(value("X-Frame-Options"), "DENY", path)
        assertEquals(value("Referrer-Policy"), "no-referrer", path)
      assert(!NetServer.ContentPolicy.contains("unsafe"))
      assertEquals(
        NetServer.contentPolicy(Set("https://xblast.example.org", "http://127.0.0.1:8787")),
        NetServer.ContentPolicy + "; connect-src 'self' ws://127.0.0.1:8787 wss://xblast.example.org"
      )
    }
  }

  test("two players with accounts: the match counts, and the ranking list says so") {
    withServer() { net =>
      def signed(client: Client): Standing = client.until { case Signed(standing) => standing }
      val ann = new Client(net)
      val bob = new Client(net)
      ann.say(Login(Protocol.Version, 1, "Ann", "correct horse", true))
      bob.say(Login(Protocol.Version, 1, "Bob", "battery staple", true))
      assertEquals(signed(ann), Standing("Ann", 1000, 0))
      assertEquals(signed(bob), Standing("Bob", 1000, 0))
      // a wrong password ends the connection; a guest cannot take the name
      val wrong = new Client(net)
      wrong.say(Login(Protocol.Version, 1, "Ann", "wrong horse", false))
      assertEquals(wrong.next(), Refused("wrong name or password"))
      val guest = new Client(net)
      guest.say(Hello(Protocol.Version, 1, "Ann"))
      assertEquals(guest.next(), Refused("somebody has this name already"))
      ann.say(Create)
      val code = ann.until { case RoomState(code, _, _, _, _) => code }
      bob.say(Enter(code))
      bob.until { case RoomState(_, players, _, _, _) if players.length == 2 => () }
      ann.say(Configure(RoomSettings(bots = 0, lives = 1, wins = 1, teams = 0)))
      ann.say(Start)
      // both press keys until the match is over and its ranking comes
      def play(client: Client, seed: Int): CompletableFuture[Vector[RankChange]] =
        CompletableFuture.supplyAsync { () =>
          val keys = new scala.util.Random(seed)
          var frames = 0
          var result = Option.empty[Vector[RankChange]]
          while result.isEmpty do
            client.next() match
              case _: LevelStart => client.say(Input(0x08))
              case _: Frames     =>
                frames += 1
                if frames % 3 == 0 then
                  client.say(Input(if keys.nextBoolean() then 0x08 else 1 + keys.nextInt(5)))
              case Ranked(changes) => result = Some(changes)
              case _               => ()
          result.get
        }
      val results = Vector(play(ann, 1), play(bob, 2))
      val changes = results.map(_.get(150, TimeUnit.SECONDS))
      assertEquals(changes(0), changes(1))
      assertEquals(changes(0).map(_.name), Vector("Ann", "Bob"))
      assertEquals(changes(0).map(_.after).sorted, Vector(903, 1098))
      val after = signed(ann)
      assertEquals(after.games, 1)
      ann.say(AskStandings)
      val list = ann.until { case Standings(list) => list }
      assertEquals(list.map(_.points), Vector(1098, 903))
      assertEquals(list.map(_.games), Vector(1, 1))
      assert(list.contains(after))
      // the account is there for the next visit, with its new ranking
      ann.leave()
      connections(net, 1)
      val back = new Client(net)
      back.say(Login(Protocol.Version, 1, "ann", "correct horse", false))
      assertEquals(signed(back), after)
    }
  }

  /** True if the server takes one more connection. */
  test("a silent client stays as long as it answers the pings of the server") {
    withServer(idleMillis = 600) { net =>
      // the page of a browser that is hidden: its timers sleep, the browser still answers pings
      val quiet = new Client(net)
      quiet.say(Hello(Protocol.Version, 1, "Ann", 0))
      quiet.until { case Welcome(_, _, _) => () }
      // this one answers nothing at all
      val gone = new Client(net, deaf = true)
      gone.say(Hello(Protocol.Version, 1, "Bob", 0))
      connections(net, 2)
      Thread.sleep(3000)
      assertEquals(net.counts()._1, 1)
      // the one that stayed is the quiet one: the server still talks with it
      quiet.say(Ping(7))
      assertEquals(quiet.until { case Pong(time) => time }, 7)
    }
  }

  private def accepted(net: NetServer, forwarded: Option[String] = None): Option[Client] =
    try Some(new Client(net, forwarded = forwarded))
    catch case _: java.util.concurrent.ExecutionException => None

  test("an address has a limit of connections at the same time") {
    withServer(perAddress = 2) { net =>
      val first = accepted(net).get
      val second = accepted(net).get
      connections(net, 2)
      assertEquals(accepted(net), None)
      // an address that the client gives itself changes nothing: there is no proxy
      assertEquals(accepted(net, Some("10.9.9.9")), None)
      first.leave()
      connections(net, 1)
      val third = accepted(net).get
      connections(net, 2)
      second.cut()
      third.cut()
      connections(net, 0)
    }
  }

  test("an address has a limit of new connections per minute") {
    withServer(newPerMinute = 3) { net =>
      for _ <- 0 until 3 do accepted(net).get.leave()
      assertEquals(accepted(net), None)
      connections(net, 0)
    }
  }

  test("behind a proxy, the address is the one that the proxy saw") {
    withServer(proxied = true, perAddress = 1) { net =>
      // the proxy adds its address at the end: what the client wrote before does not count
      val one = accepted(net, Some("10.0.0.1")).get
      assertEquals(accepted(net, Some("10.0.0.1")), None)
      assertEquals(accepted(net, Some("1.2.3.4, 10.0.0.1")), None)
      val two = accepted(net, Some("10.0.0.1, 10.0.0.2")).get
      val six = accepted(net, Some("2001:db8::1")).get
      connections(net, 3)
      // something that is not an address: the address of the proxy itself counts
      val odd = accepted(net, Some("<script>")).get
      assertEquals(accepted(net, Some("not an address")), None)
      Vector(one, two, six, odd).foreach(_.cut())
      connections(net, 0)
    }
  }
