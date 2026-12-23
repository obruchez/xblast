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
  private def withServer(origins: Set[String] = Set.empty)(test: NetServer => Unit): Unit =
    val web = Files.createTempDirectory("xblast-web")
    Files.writeString(web.resolve("index.html"), "the page")
    Files.createDirectory(web.resolve("sub"))
    val random = new java.util.Random(7)
    val store = new ReplayStore(Files.createTempDirectory("xblast-replays"))
    val net = new NetServer(
      new Hub(new LevelSet(files), () => random.nextInt(), keep = Some(store.save)),
      NetServer.Config(
        port = 0,
        origins = origins,
        web = Some(web),
        tickMillis = 1,
        replays = Some(store)
      )
    )
    net.start()
    try test(net)
    finally net.stop()

  /** A client: what the server sends waits in a queue. */
  private final class Client(net: NetServer, origin: Option[String] = None)
      extends WebSocket.Listener:
    private val queue = new LinkedBlockingQueue[ServerMessage]
    private val parts = new ByteArrayOutputStream
    val closed = new CompletableFuture[Int]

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
    }
  }
