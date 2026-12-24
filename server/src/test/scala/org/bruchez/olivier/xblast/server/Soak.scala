package org.bruchez.olivier.xblast.server

import java.io.ByteArrayOutputStream
import java.net.URI
import java.net.http.{HttpClient, WebSocket}
import java.nio.ByteBuffer
import java.nio.file.Paths
import java.util.concurrent.{CompletionStage, Executors, TimeUnit}
import java.util.concurrent.atomic.{AtomicInteger, AtomicLong}

import scala.util.Random

import org.bruchez.olivier.xblast.protocol.*
import org.bruchez.olivier.xblast.sim.Rules

/** Players that are programs, for a long test of a server that runs: they connect with real
  * WebSockets, open rooms, play match after match with random keys, and check every frame of the
  * server with a game of their own, as the page does. Some of them lose their connection from time
  * to time and come back.
  *
  * {{{
  * java -cp ... org.bruchez.olivier.xblast.server.Soak ws://127.0.0.1:8787/ws ORIGIN ROOMS HUMANS BOTS MINUTES
  * }}}
  *
  * The server must run with `XBLAST_PROXY=1`: each player says an address of its own in
  * `X-Forwarded-For`, so the limit of connections per address is the real one.
  */
object Soak:

  private val problems = new AtomicInteger
  private val matches = new AtomicInteger
  private val levels = new AtomicInteger
  private val frames = new AtomicLong
  private val returns = new AtomicInteger
  private val pings = new AtomicInteger
  private val pingSum = new AtomicLong
  private val pingMax = new AtomicLong
  private val gapMax = new AtomicLong
  private val late = new AtomicInteger
  private val losses = new AtomicInteger
  @volatile private var over = false

  // XBLAST_SOAK_PASSWORD: the players have accounts with this password, so their matches count for
  // the ranking and are written. The server may then stop and start again during the test: a lost
  // connection is not a problem, the players come back when they can.
  private val password: Option[String] = sys.env.get("XBLAST_SOAK_PASSWORD")
  private def resilient: Boolean = password.nonEmpty

  // XBLAST_SOAK_LIVES, XBLAST_SOAK_WINS: the settings of the matches (2 and 2); 1 and 1 for many
  // short matches
  private val lives: Int = sys.env.get("XBLAST_SOAK_LIVES").flatMap(_.toIntOption).getOrElse(2)
  private val wins: Int = sys.env.get("XBLAST_SOAK_WINS").flatMap(_.toIntOption).getOrElse(2)

  private def problem(who: String, what: String): Unit =
    if !over then
      val n = problems.incrementAndGet()
      if n <= 40 then println(s"PROBLEM $who: $what")

  private final class Room(val humans: Int, val bots: Int):
    @volatile var code: Option[String] = None

  private final class Player(
      http: HttpClient,
      url: String,
      origin: String,
      address: String,
      name: String,
      room: Room,
      leader: Boolean,
      files: LevelSet,
      seed: Int
  ) extends WebSocket.Listener:
    private val random = new Random(seed)
    private val parts = new ByteArrayOutputStream
    private var view = new MatchView(files.get)
    private var socket: Option[WebSocket] = None
    private var token = 0L
    private var welcomed = false
    private var inRoom = false
    private var asked = 0L
    private var lastFrames = 0L
    private var reported = false
    // the account exists; when to try to connect again
    private var made = false
    private var retry = 0L
    private val began = System.nanoTime()

    /** The connection is gone, and nobody asked for it. */
    private def lost(what: String): Unit =
      socket = None
      if resilient then
        losses.incrementAndGet()
        retry = System.nanoTime() + 2000000000L
        if leader then room.code = None
      else problem(name, what)

    private def millis: Int = ((System.nanoTime() - began) / 1000000).toInt

    def connect(): Unit = synchronized {
      welcomed = false
      inRoom = false
      lastFrames = 0
      view = new MatchView(files.get)
      parts.reset()
      try
        val ws = http
          .newWebSocketBuilder()
          .header("Origin", origin)
          .header("X-Forwarded-For", address)
          .buildAsync(URI.create(url), this)
          .get(20, TimeUnit.SECONDS)
        socket = Some(ws)
        password match
          case Some(secret) =>
            say(ClientMessage.Login(Protocol.Version, Rules.Version, name, secret, !made))
          case None => say(ClientMessage.Hello(Protocol.Version, Rules.Version, name, token))
      catch case e: Exception => lost(s"no connection: $e")
    }

    private def say(message: ClientMessage): Unit =
      for ws <- socket do
        try ws.sendBinary(ByteBuffer.wrap(Codec.encode(message)), true).get(20, TimeUnit.SECONDS)
        catch case e: Exception => problem(name, s"cannot send $message: $e")

    override def onBinary(ws: WebSocket, data: ByteBuffer, last: Boolean): CompletionStage[?] =
      synchronized {
        if socket.contains(ws) then
          val bytes = new Array[Byte](data.remaining)
          data.get(bytes)
          parts.write(bytes)
          if last then
            val all = parts.toByteArray
            parts.reset()
            Codec.decodeServer(all) match
              case Left(why)      => problem(name, s"a message that cannot be read: $why")
              case Right(message) => receive(message)
      }
      ws.request(1)
      null

    override def onClose(ws: WebSocket, status: Int, reason: String): CompletionStage[?] =
      synchronized {
        if socket.contains(ws) then lost(s"the server closed the connection: $status $reason")
      }
      null

    override def onError(ws: WebSocket, error: Throwable): Unit =
      synchronized {
        if socket.contains(ws) then lost(s"the connection failed: $error")
      }

    private def receive(message: ServerMessage): Unit =
      import ServerMessage.*
      message match
        case Welcome(_, _, secret) =>
          token = secret
          welcomed = true
          made = true
        case Refused(why) =>
          // the account was made just before the server stopped
          if resilient && (why.contains("has this name already") || why.contains("is taken")) then
            made = true
          if !resilient then problem(name, s"refused: $why")
        case Failed(why)   => if !resilient then problem(name, s"failed: $why")
        case _: LobbyState =>
          if !inRoom then
            if leader && room.code.isEmpty then say(ClientMessage.Create)
            else if !leader then room.code.foreach(code => say(ClientMessage.Enter(code)))
        case state: RoomState =>
          inRoom = true
          if leader then
            room.code = Some(state.code)
            val now = System.nanoTime()
            val ready = !state.playing && state.players.length >= room.humans &&
              state.players.headOption.contains(name)
            if ready && now - asked > 2000000000L then
              asked = now
              say(ClientMessage.Configure(RoomSettings(room.bots, lives, wins, 0)))
              say(ClientMessage.Start)
        case Pong(time) =>
          val delay = math.max(0, millis - time).toLong
          pings.incrementAndGet()
          pingSum.addAndGet(delay)
          pingMax.accumulateAndGet(delay, math.max)
        case _ =>
          message match
            // a view is for one match
            case _: MatchStart =>
              view = new MatchView(files.get)
              reported = false
              lastFrames = 0
            case _: Frames =>
              frames.incrementAndGet()
              val now = System.nanoTime()
              if lastFrames != 0 && view.phase == MatchPhase.Playing then
                val gap = (now - lastFrames) / 1000000
                gapMax.accumulateAndGet(gap, math.max)
                if gap > 250 then late.incrementAndGet()
              lastFrames = now
            case _: LevelStart => lastFrames = 0
            case _: LevelEnd   => if leader then levels.incrementAndGet()
            case MatchEnd      => if leader then matches.incrementAndGet()
            case _             => ()
          view.receive(message)
          for why <- view.problem if !reported do
            reported = true
            problem(name, s"the game of the client: $why")

    /** One step of this player: 20 times per second. */
    def step(tick: Long): Unit = synchronized {
      if socket.isEmpty && resilient && System.nanoTime() > retry then
        retry = System.nanoTime() + 2000000000L
        connect()
      if socket.nonEmpty && welcomed then
        if tick % 100 == seed % 100 then say(ClientMessage.Ping(millis))
        // the lobby is only sent when it changes: a player who waits for the code of the room
        if !inRoom && !leader && tick % 20 == 0 then
          room.code.foreach(code => say(ClientMessage.Enter(code)))
        view.phase match
          case MatchPhase.Intro   => if random.nextInt(4) == 0 then say(ClientMessage.Input(0x08))
          case MatchPhase.Playing =>
            if random.nextInt(3) == 0 then
              val key = if random.nextBoolean() then 0x08 else 1 + random.nextInt(6)
              say(ClientMessage.Input(key))
          case _ => ()
        // the connection is lost, and the player comes back
        if !resilient && !leader && inRoom && random.nextInt(4000) == 0 then
          socket.foreach(_.abort())
          socket = None
          returns.incrementAndGet()
          reported = false
          connect()
    }

    def close(): Unit = synchronized {
      socket.foreach(_.abort())
      socket = None
    }

  def main(args: Array[String]): Unit =
    val url = args(0)
    val origin = args(1)
    val rooms = args(2).toInt
    val humans = args(3).toInt
    val bots = args(4).toInt
    val minutes = args(5).toInt
    val files = LevelSet.read(Paths.get(sys.env.getOrElse("XBLAST_LEVELS", "assets/levels")))
    val http = HttpClient.newHttpClient()
    val players =
      for
        r <- 0 until rooms
        room = new Room(humans, bots)
        p <- 0 until humans
      yield new Player(
        http,
        url,
        origin,
        s"10.${r / 250}.${r % 250}.${p + 1}",
        s"R${r}P$p",
        room,
        p == 0,
        files,
        r * 16 + p + 1
      )
    println(s"${players.length} players in $rooms rooms, $bots bots per room, $minutes minutes")
    players.foreach { player =>
      player.connect()
      Thread.sleep(100)
    }
    val clock = Executors.newScheduledThreadPool(4)
    val tick = new AtomicLong
    clock.scheduleAtFixedRate(
      () =>
        val t = tick.incrementAndGet()
        players.foreach { player =>
          try player.step(t)
          catch case e: Exception => problem("step", e.toString)
        }
      ,
      1000,
      50,
      TimeUnit.MILLISECONDS
    )
    val started = System.nanoTime()
    def line(): String =
      val n = math.max(1, pings.get)
      s"${(System.nanoTime() - started) / 60000000000L} min: ${matches.get} matches, " +
        s"${levels.get} levels, ${frames.get} frame messages, ${returns.get} returns, " +
        s"ping mean ${pingSum.get / n} ms max ${pingMax.get} ms, " +
        s"longest wait for a frame ${gapMax.get} ms (${late.get} over 250 ms), " +
        (if resilient then s"${losses.get} lost connections, " else "") +
        s"${problems.get} problems"
    for _ <- 0 until minutes do
      Thread.sleep(60000)
      println(line())
    over = true
    clock.shutdownNow()
    players.foreach(_.close())
    println("END " + line())
    sys.exit(if problems.get == 0 then 0 else 1)
