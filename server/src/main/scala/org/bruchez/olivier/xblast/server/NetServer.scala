package org.bruchez.olivier.xblast.server

import java.nio.ByteBuffer
import java.nio.file.Path
import java.time.Duration
import java.util.concurrent.{CompletableFuture, ConcurrentHashMap, Executors}
import java.util.concurrent.{ScheduledExecutorService, TimeUnit}
import java.util.concurrent.atomic.{AtomicInteger, AtomicLong}

import org.eclipse.jetty.server.{Handler, HttpConfiguration, HttpConnectionFactory, Request}
import org.eclipse.jetty.server.{Response, Server, ServerConnector}
import org.eclipse.jetty.util.Callback as JettyCallback
import org.eclipse.jetty.server.handler.{ContextHandler, ResourceHandler}
import org.eclipse.jetty.util.resource.ResourceFactory
import org.eclipse.jetty.websocket.api.{Callback, Session, StatusCode}
import org.eclipse.jetty.websocket.server.WebSocketUpgradeHandler
import org.slf4j.LoggerFactory

import org.bruchez.olivier.xblast.protocol.Protocol

/** The network of the server: WebSocket connections at `/ws`, one binary message of the protocol
  * per WebSocket message. Everything else is the hub.
  *
  * The hub runs in one thread of its own. The network threads only hand it what comes, and never
  * wait for it.
  */
final class NetServer(hub: Hub, config: NetServer.Config):
  import NetServer.*

  private val log = LoggerFactory.getLogger(classOf[NetServer])

  private val loop: ScheduledExecutorService = Executors.newSingleThreadScheduledExecutor { task =>
    val thread = new Thread(task, "hub")
    thread.setDaemon(true)
    thread
  }

  /** Runs something in the thread of the hub, a little later. */
  def post(task: Runnable): Unit = inHub(task.run())

  private val limiter = new AddressLimiter(config.perAddress, config.newPerMinute)
  private val policy = contentPolicy(config.origins)
  // the connections that were refused before they opened: another site, or too many of an address
  private val turnedAway = new AtomicLong
  private var ticks = 0L
  private var written = ""
  // the connections that are open, for the question that the server asks them from time to time
  private val open = ConcurrentHashMap.newKeySet[Endpoint]()
  // the answer to GET /now: written by the hub once per second, read by the threads of the network
  @volatile private var now = nowText(0, 0, 0)

  /** The address that a request comes from. Behind a proxy, it is the last address of
    * `X-Forwarded-For`: the one that the proxy saw itself.
    */
  private def address(request: Request): String =
    val direct = Request.getRemoteAddr(request)
    if !config.proxied then direct
    else
      val values = request.getHeaders.getValuesList("X-Forwarded-For")
      val last = if values.isEmpty then "" else values.get(values.size - 1).split(',').last.trim
      val fine = last.nonEmpty && last.length <= 45 &&
        last.forall(c => c == '.' || c == ':' || Character.digit(c, 16) >= 0)
      if fine then last else direct

  /** Runs something in the thread of the hub. A failure there must not stop the thread. */
  private def inHub(task: => Unit): Unit =
    try
      loop.execute { () =>
        try task
        catch case e: Throwable => log.error("the hub failed", e)
      }
    catch case _: java.util.concurrent.RejectedExecutionException => () // the server stops

  /** @param from
    *   the address of the client
    */
  private final class Endpoint(from: String)
      extends Session.Listener.AbstractAutoDemanding
      with Connection:
    // the messages of this client that the hub has not seen yet
    private val waiting = new AtomicInteger
    // 1 while the connection counts for its address
    private val counted = new AtomicInteger
    // when the client said something last: a message, or the answer to a ping
    @volatile private var heard = System.nanoTime

    override def onWebSocketOpen(session: Session): Unit =
      super.onWebSocketOpen(session)
      if limiter.opened(from) then
        counted.set(1)
        heard = System.nanoTime
        open.add(this)
        inHub(hub.connected(this))
      else session.disconnect()

    private def over(): Unit =
      open.remove(this)
      if counted.compareAndSet(1, 0) then limiter.closed(from)
      inHub(hub.disconnected(this))

    override def onWebSocketPong(payload: ByteBuffer): Unit = heard = System.nanoTime

    /** Is the client still there? A browser answers a ping by itself, even for a page that is
      * hidden and whose timers sleep. A client that answers nothing for too long is closed.
      */
    def ask(): Unit =
      val session = getSession
      if System.nanoTime - heard > config.idleMillis * 1000000L then session.disconnect()
      else
        try session.sendPing(ByteBuffer.allocate(0), Callback.NOOP)
        catch case _: Exception => session.disconnect()

    override def onWebSocketBinary(payload: ByteBuffer, callback: Callback): Unit =
      val bytes = new Array[Byte](payload.remaining)
      payload.get(bytes)
      callback.succeed()
      heard = System.nanoTime
      // a client that sends faster than the hub reads is not served
      if waiting.incrementAndGet() > MaxWaiting then getSession.disconnect()
      else
        inHub {
          waiting.decrementAndGet()
          hub.received(this, bytes)
        }

    override def onWebSocketText(message: String): Unit =
      getSession.close(StatusCode.BAD_DATA, "binary messages only", Callback.NOOP)

    override def onWebSocketClose(statusCode: Int, reason: String): Unit = over()

    override def onWebSocketError(cause: Throwable): Unit = over()

    def send(bytes: Array[Byte]): Unit =
      val session = getSession
      // a client that does not read what it gets is closed: the queue of Jetty has a limit
      try
        session.sendBinary(
          ByteBuffer.wrap(bytes),
          Callback.from(() => (), _ => session.disconnect())
        )
      catch case _: Exception => session.disconnect()

    def close(): Unit =
      // after what was sent before: the client reads why it is refused
      getSession.close(StatusCode.POLICY_VIOLATION, "refused", Callback.NOOP)

  private val server = new Server()
  private val connector =
    val http = new HttpConfiguration()
    http.setSendServerVersion(false)
    http.setSendXPoweredBy(false)
    http.setRequestHeaderSize(8192)
    val c = new ServerConnector(server, new HttpConnectionFactory(http))
    c.setHost(config.host)
    c.setPort(config.port)
    c.setIdleTimeout(IdleSeconds * 1000L)
    c

  locally {
    server.addConnector(connector)
    val context = new ContextHandler("/")
    server.setHandler(context)
    val upgrade = WebSocketUpgradeHandler.from(
      server,
      context,
      container =>
        container.setMaxBinaryMessageSize(Protocol.MaxClientMessage)
        container.setMaxTextMessageSize(Protocol.MaxClientMessage)
        container.setIdleTimeout(Duration.ofSeconds(IdleSeconds))
        container.setMaxOutgoingFrames(MaxOutgoing)
        container.addMapping(
          "/ws",
          (request, response, callback) =>
            // a page of another site must not connect the browser of a visitor to this server
            val origin = request.getHeaders.get("Origin")
            if config.origins.nonEmpty && (origin == null || !config.origins.contains(origin))
            then
              turnedAway.incrementAndGet()
              Response.writeError(request, response, callback, 403)
              null
            else
              val from = address(request)
              if limiter.allow(from) then new Endpoint(from)
              else
                turnedAway.incrementAndGet()
                Response.writeError(request, response, callback, 429)
                null
        )
    )
    // every answer says what a browser may do with it: nothing but the files of this server
    val headers = new Handler.Wrapper:
      override def handle(request: Request, response: Response, callback: JettyCallback): Boolean =
        val fields = response.getHeaders
        fields.put("Content-Security-Policy", policy)
        fields.put("X-Content-Type-Options", "nosniff")
        fields.put("X-Frame-Options", "DENY")
        fields.put("Referrer-Policy", "no-referrer")
        fields.put("Cross-Origin-Opener-Policy", "same-origin")
        fields.put("Permissions-Policy", "camera=(), microphone=(), geolocation=()")
        super.handle(request, response, callback)
    context.setHandler(headers)
    headers.setHandler(upgrade)
    // the replays: GET /replay/NAME
    val replays = new Handler.Wrapper:
      override def handle(request: Request, response: Response, callback: JettyCallback): Boolean =
        val path = Request.getPathInContext(request)
        if !path.startsWith(ReplayPath) then super.handle(request, response, callback)
        else
          val bytes =
            if request.getMethod != "GET" then None
            else config.replays.flatMap(_.read(path.drop(ReplayPath.length)))
          bytes match
            case None       => Response.writeError(request, response, callback, 404)
            case Some(file) =>
              response.setStatus(200)
              response.getHeaders.put("Content-Type", "application/octet-stream")
              response.getHeaders.put("X-Content-Type-Options", "nosniff")
              // a replay never changes
              response.getHeaders.put("Cache-Control", "public, max-age=31536000, immutable")
              response.write(true, ByteBuffer.wrap(file), callback)
          true
    // what a visitor may know before connecting: GET /now. The answer is ready: a request costs
    // nothing, and does not touch the hub
    val presence = new Handler.Wrapper:
      override def handle(request: Request, response: Response, callback: JettyCallback): Boolean =
        if Request.getPathInContext(request) != NowPath then
          super.handle(request, response, callback)
        else
          if request.getMethod != "GET" then Response.writeError(request, response, callback, 404)
          else
            response.setStatus(200)
            response.getHeaders.put("Content-Type", "application/json")
            response.getHeaders.put("Cache-Control", "no-store")
            response.write(true, ByteBuffer.wrap(now.getBytes("UTF-8")), callback)
          true
    upgrade.setHandler(presence)
    presence.setHandler(replays)
    // the files of the browser client, if this server gives them out too
    config.web.foreach { directory =>
      val files = new ResourceHandler()
      // the real path: Jetty gives out nothing through a link
      files.setBaseResource(ResourceFactory.of(files).newResource(directory.toRealPath()))
      files.setDirAllowed(false)
      files.setWelcomeFiles("index.html")
      files.setCacheControl("no-cache")
      replays.setHandler(files)
    }
  }

  /** The port that the server listens on: useful when the configuration says 0 (any free port). */
  def port: Int = connector.getLocalPort

  def start(): Unit =
    server.start()
    // a failure must not stop the clock of the hub
    val pace = config.tickMillis.toLong
    val each = math.max(1L, StatusSeconds * 1000L / math.max(1L, pace))
    val second = math.max(1L, 1000L / math.max(1L, pace))
    val frame: Runnable = () =>
      try
        hub.tick()
        ticks += 1
        if ticks % second == 0 then
          val (players, rooms, waiting) = hub.presence
          now = nowText(players, rooms, waiting)
        // a line in the log from time to time, when something changed
        if ticks % each == 0 then
          val line = statusLine(hub.status, turnedAway.get)
          if line != written then
            written = line
            log.info(line)
      catch case e: Throwable => log.error("the hub failed", e)
    loop.scheduleAtFixedRate(frame, pace, pace, TimeUnit.MILLISECONDS)
    // a connection that fails here must not stop the pings of the others
    val alive: Runnable = () =>
      open.forEach { endpoint =>
        try endpoint.ask()
        catch case e: Throwable => log.error("a ping failed", e)
      }
    val period = math.max(1L, config.idleMillis / PingsPerIdle)
    loop.scheduleAtFixedRate(alive, period, period, TimeUnit.MILLISECONDS)

  def stop(): Unit =
    server.stop()
    loop.shutdownNow()

  /** Waits until the server stops. */
  def join(): Unit = server.join()

  /** The connections, the rooms and the matches of the hub, read in its thread. */
  def counts(): (Int, Int, Int) =
    val result = new CompletableFuture[(Int, Int, Int)]
    inHub(result.complete((hub.connections, hub.roomCount, hub.matches)))
    result.get(10, TimeUnit.SECONDS)

object NetServer:

  /** @param port
    *   0 for any free port
    * @param origins
    *   the sites whose pages may connect (`https://example.org`); none: any site, for tests
    * @param web
    *   a directory of files to give out, or none
    * @param tickMillis
    *   the time between two frames: 50 for a real game
    * @param replays
    *   the replays to give out at `/replay/NAME`, or none
    * @param proxied
    *   the server is behind a proxy that nobody can go around: the address of a client is the one
    *   that the proxy gives in `X-Forwarded-For`
    * @param perAddress
    *   the connections that one address can have at the same time
    * @param newPerMinute
    *   the connections that one address can ask for in one minute
    * @param idleMillis
    *   a client that says nothing for this long, and does not answer the pings, is closed
    */
  final case class Config(
      host: String = "127.0.0.1",
      port: Int = 8787,
      origins: Set[String] = Set.empty,
      web: Option[Path] = None,
      tickMillis: Int = 50,
      replays: Option[ReplayStore] = None,
      proxied: Boolean = false,
      perAddress: Int = 16,
      newPerMinute: Int = 60,
      idleMillis: Int = IdleSeconds * 1000
  )

  /** A page of this server runs only the code and the styles of this server, sends its forms
    * nowhere, and is not shown inside another page.
    */
  val ContentPolicy: String =
    "default-src 'self'; object-src 'none'; base-uri 'none'; frame-ancestors 'none'; " +
      "form-action 'none'"

  /** The policy for a server at these sites. The address of the WebSocket is said too: not every
    * browser takes it as a part of the site itself.
    */
  def contentPolicy(origins: Set[String]): String =
    val sockets = origins.toVector.sorted.collect {
      case origin if origin.startsWith("https://") => "wss://" + origin.drop("https://".length)
      case origin if origin.startsWith("http://")  => "ws://" + origin.drop("http://".length)
    }
    if sockets.isEmpty then ContentPolicy
    else s"$ContentPolicy; connect-src 'self' ${sockets.mkString(" ")}"

  val ReplayPath = "/replay/"
  val NowPath = "/now"

  /** The answer to `GET /now`: the people, the rooms, and the rooms that wait for players. */
  def nowText(players: Int, rooms: Int, waiting: Int): String =
    s"""{"players":$players,"rooms":$rooms,"waiting":$waiting}"""

  /** A connection that says nothing for this long is closed. The server sends a ping from time to
    * time, and the answer counts: the page of a browser does not have to say anything itself.
    */
  val IdleSeconds = 30

  /** the pings that the server sends in the time after which a silent connection is closed */
  val PingsPerIdle = 3

  /** how often the log gets a line about what the server does, if something changed */
  val StatusSeconds = 600

  /** The line of the log: numbers only, no name and no address. */
  def statusLine(status: Hub.Status, turnedAway: Long): String =
    s"now: ${status.connections} connections, ${status.rooms} rooms, ${status.playing} matches; " +
      s"since the start: ${status.matches} matches, ${status.accounts} new accounts, " +
      s"${status.refused} logins refused, $turnedAway connections refused"

  /** the messages of one client that can wait for the hub */
  val MaxWaiting = 200

  /** the messages for one client that can wait for its network */
  val MaxOutgoing = 4096
