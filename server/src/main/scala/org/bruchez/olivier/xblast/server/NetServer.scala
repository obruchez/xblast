package org.bruchez.olivier.xblast.server

import java.nio.ByteBuffer
import java.nio.file.Path
import java.time.Duration
import java.util.concurrent.{CompletableFuture, Executors, ScheduledExecutorService, TimeUnit}
import java.util.concurrent.atomic.AtomicInteger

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

  /** Runs something in the thread of the hub. A failure there must not stop the thread. */
  /** Runs something in the thread of the hub, a little later. */
  def post(task: Runnable): Unit = inHub(task.run())

  private def inHub(task: => Unit): Unit =
    try
      loop.execute { () =>
        try task
        catch case e: Throwable => log.error("the hub failed", e)
      }
    catch case _: java.util.concurrent.RejectedExecutionException => () // the server stops

  private final class Endpoint extends Session.Listener.AbstractAutoDemanding with Connection:
    // the messages of this client that the hub has not seen yet
    private val waiting = new AtomicInteger

    override def onWebSocketOpen(session: Session): Unit =
      super.onWebSocketOpen(session)
      inHub(hub.connected(this))

    override def onWebSocketBinary(payload: ByteBuffer, callback: Callback): Unit =
      val bytes = new Array[Byte](payload.remaining)
      payload.get(bytes)
      callback.succeed()
      // a client that sends faster than the hub reads is not served
      if waiting.incrementAndGet() > MaxWaiting then getSession.disconnect()
      else
        inHub {
          waiting.decrementAndGet()
          hub.received(this, bytes)
        }

    override def onWebSocketText(message: String): Unit =
      getSession.close(StatusCode.BAD_DATA, "binary messages only", Callback.NOOP)

    override def onWebSocketClose(statusCode: Int, reason: String): Unit =
      inHub(hub.disconnected(this))

    override def onWebSocketError(cause: Throwable): Unit =
      inHub(hub.disconnected(this))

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
              Response.writeError(request, response, callback, 403)
              null
            else new Endpoint
        )
    )
    context.setHandler(upgrade)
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
    upgrade.setHandler(replays)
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
    val frame: Runnable = () =>
      try hub.tick()
      catch case e: Throwable => log.error("the hub failed", e)
    val pace = config.tickMillis.toLong
    loop.scheduleAtFixedRate(frame, pace, pace, TimeUnit.MILLISECONDS)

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
    */
  final case class Config(
      host: String = "127.0.0.1",
      port: Int = 8787,
      origins: Set[String] = Set.empty,
      web: Option[Path] = None,
      tickMillis: Int = 50,
      replays: Option[ReplayStore] = None
  )

  val ReplayPath = "/replay/"

  /** a connection that says nothing for this long is closed (the clients send a ping in time) */
  val IdleSeconds = 30

  /** the messages of one client that can wait for the hub */
  val MaxWaiting = 200

  /** the messages for one client that can wait for its network */
  val MaxOutgoing = 4096
