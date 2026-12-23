package org.bruchez.olivier.xblast.client

import scala.collection.mutable
import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue
import scala.scalajs.js
import scala.util.{Failure, Success}
import scala.scalajs.js.typedarray.{
  ArrayBuffer,
  Int8Array,
  byteArray2Int8Array,
  int8Array2ByteArray
}

import org.scalajs.dom

import org.bruchez.olivier.xblast.protocol.*
import org.bruchez.olivier.xblast.sim.Rules

/** The games with other people: the connection to the server of this page, the lobby, the room, and
  * the match on the screen.
  *
  * Everything that comes from the server is shown as text, never as a piece of the page.
  *
  * When the connection is lost, the page connects again by itself a few times: with the token of
  * the server, the player is back in the room and in the match. The token stays in the storage of
  * the tab, so loading the page again does the same.
  *
  * @param name
  *   the name of the player, from the settings
  * @param onMatch
  *   a match starts: the local game must stop
  * @param toGame
  *   gives the keyboard back to the game
  */
final class Online(stage: Stage, name: () => String, onMatch: () => Unit, toGame: () => Unit):
  import ClientMessage.*
  import ServerMessage.*

  private val root = dom.document.getElementById("online")

  private var socket: Option[dom.WebSocket] = None
  private var welcomed = false
  private var myName = ""
  private var lobby: Option[LobbyState] = None
  private var room: Option[RoomState] = None
  private var game: Option[OnlineGame] = None
  private var notice = ""
  private var delay: Option[Int] = None
  // the secret that gives this player its place back, from the last Welcome
  private var token = 0L
  // the server said hello since the visitor asked for a connection
  private var known = false
  // the visitor, or the server, wants the connection to end
  private var over = false
  private var attempts = 0
  // the match was asked again, and how often in this match
  private var resyncing = false
  private var resyncs = 0
  // the room of the link that brought the visitor here
  private var wanted: Option[String] = Online.roomOf(dom.window.location.hash)
  // a match that is played again, and the name of the replay of the last match of the room
  private var replay: Option[ReplayGame] = None
  private var lastReplay: Option[String] = None

  private val files = mutable.Map.empty[String, Option[LevelFile]]
  private def level(name: String): Option[LevelFile] =
    files.getOrElseUpdate(
      name,
      stage.levels
        .file(name + ".xal")
        .map(bytes => new LevelFile(name, new String(bytes, "ISO-8859-1")))
    )

  /** True while a match is on the screen. */
  def playing: Boolean = game.nonEmpty

  /** The local game takes the screen: the match of the room, if any, is not shown any more. */
  def toLocal(): Unit =
    game.foreach(_.stop())
    game = None
    endReplay()
    render()

  private def endReplay(): Unit =
    replay.foreach(_.stop())
    replay = None

  /** Gets a replay from the server of this page, and plays it. */
  private def watch(id: String): Unit =
    val loaded =
      for
        response <- dom.fetch(s"replay/$id").toFuture
        _ = if !response.ok then throw new RuntimeException("it is not on the server any more")
        buffer <- response.arrayBuffer().toFuture
      yield Replay
        .read(int8Array2ByteArray(new Int8Array(buffer)))
        .filterOrElse(_.rules == Rules.Version, "it is for other rules")
        .fold(why => throw new RuntimeException(why), identity)
    loaded.onComplete {
      case Success(saved)   => play(saved, 0, 1)
      case Failure(problem) =>
        notice = s"This replay cannot be played: ${problem.getMessage}."
        render()
    }

  /** Reads a replay file of the visitor, and plays it. */
  private def open(file: dom.File): Unit =
    if file.size > Replay.MaxBytes then
      notice = "This replay cannot be played: the file is too large."
      render()
    else
      file.arrayBuffer().toFuture.onComplete { result =>
        val read = result.toEither.left
          .map(_ => "the file cannot be read")
          .flatMap(buffer => Replay.read(int8Array2ByteArray(new Int8Array(buffer))))
          .filterOrElse(_.rules == Rules.Version, "it is for other rules")
        read match
          case Right(saved) => play(saved, 0, 1)
          case Left(why)    =>
            notice = s"This replay cannot be played: $why."
            render()
      }

  /** A replay takes the screen.
    *
    * @param from
    *   the level of the match to start at
    */
  private def play(saved: Replay, from: Int, speed: Int): Unit =
    onMatch()
    game.foreach(_.stop())
    game = None
    endReplay()
    notice = ""
    replay = Some(new ReplayGame(stage, level, saved, () => render(), from, speed))
    toGame()
    render()

  private def send(message: ClientMessage): Unit =
    for s <- socket if s.readyState == dom.WebSocket.OPEN do
      s.send(byteArray2Int8Array(Codec.encode(message)).buffer)

  private def remember(): Unit =
    try
      if token == 0 then dom.window.sessionStorage.removeItem(Online.StorageKey)
      else dom.window.sessionStorage.setItem(Online.StorageKey, s"$token $myName")
    catch case _: Throwable => ()

  /** The token of this tab, if it was given for this name. */
  private def remembered(mine: String): Long =
    try
      Option(dom.window.sessionStorage.getItem(Online.StorageKey))
        .map(_.split(" ", 2))
        .collect { case Array(number, name) if name == mine => number.toLongOption.getOrElse(0L) }
        .getOrElse(0L)
    catch case _: Throwable => 0L

  /** Nothing is left of the connection. */
  private def reset(): Unit =
    socket = None
    welcomed = false
    known = false
    lobby = None
    room = None
    delay = None
    attempts = 0
    game.foreach(_.stop())
    game = None

  private def connect(): Unit =
    val mine = if known then myName else name()
    if !Protocol.validName(mine) then
      notice = "This name cannot be used with others: letters, digits, spaces and _ . - only."
      render()
    else
      if !known then
        notice = ""
        token = remembered(mine)
      over = false
      myName = mine
      val location = dom.window.location
      val scheme = if location.protocol == "https:" then "wss://" else "ws://"
      val s = new dom.WebSocket(s"$scheme${location.host}/ws")
      s.binaryType = "arraybuffer"
      s.onopen = _ => send(Hello(Protocol.Version, Rules.Version, mine, token))
      s.onmessage = event =>
        event.data match
          case buffer: ArrayBuffer =>
            Codec.decodeServer(int8Array2ByteArray(new Int8Array(buffer))) match
              case Right(message) => receive(message)
              case Left(problem)  =>
                notice = s"The server sent something that this page does not know ($problem)."
                s.close()
          case _ => s.close()
      s.onclose = _ =>
        if socket.contains(s) then
          socket = None
          welcomed = false
          delay = None
          if known && !over && attempts < Online.Attempts.length then
            // the connection was lost: the room and the match stay on the screen meanwhile
            notice = "The connection is lost. Trying again..."
            dom.window.setTimeout(
              () => if socket.isEmpty && !over then connect(),
              Online.Attempts(attempts)
            )
            attempts += 1
          else
            reset()
            if notice.isEmpty || notice.startsWith("The connection is lost") then
              notice = "There is no connection to the server."
          render()
      socket = Some(s)
      render()

  private def disconnect(): Unit =
    notice = "You left."
    over = true
    token = 0
    remember()
    // out of the room first: the server does not keep the place
    send(Leave)
    socket.foreach(_.close())

  private def receive(message: ServerMessage): Unit =
    message match
      case Welcome(_, _, secret) =>
        welcomed = true
        known = true
        attempts = 0
        resyncing = false
        token = secret
        remember()
        if notice.startsWith("The connection is lost") then notice = ""
        wanted.foreach(code => send(Enter(code)))
        wanted = None
        render()
      case Refused(reason) =>
        notice = s"The server says: $reason."
        over = true
        render()
      case Failed(reason) =>
        notice = s"The server says: $reason."
        render()
      case m: LobbyState =>
        // only somebody who is in no room gets this
        lobby = Some(m)
        room = None
        lastReplay = None
        game.foreach(_.stop())
        game = None
        render()
      case m: RoomState =>
        room = Some(m)
        // the match is over: its last picture stays until something else takes the screen
        if !m.playing then
          game.foreach(_.stop())
          resyncs = 0
        render()
      case m: MatchStart =>
        onMatch()
        game.foreach(_.stop())
        notice = ""
        resyncing = false
        endReplay()
        game = Some(new OnlineGame(stage, level, m, send))
        toGame()
        render()
      case ReplaySaved(id) =>
        lastReplay = Some(id)
        render()
      case Pong(time) =>
        delay = Some(math.max(0, (js.Date.now() % Online.Day).toInt - time))
        render()
      case other =>
        for g <- game do
          g.receive(other)
          // this page lost its way in the match: the server can send the match again
          if g.problem.nonEmpty && !resyncing && resyncs < Online.MaxResyncs then
            resyncing = true
            resyncs += 1
            send(Resync)

  // ---- the page ----

  private def element(tag: String, text: String = ""): dom.html.Element =
    val e = dom.document.createElement(tag).asInstanceOf[dom.html.Element]
    if text.nonEmpty then e.textContent = text
    e

  private def button(text: String, enabled: Boolean = true)(action: => Unit): dom.html.Element =
    val b = element("button", text).asInstanceOf[dom.html.Button]
    b.disabled = !enabled
    b.onclick = _ =>
      action
      toGame()
    b

  private def row(children: dom.Node*): dom.html.Element =
    val div = element("div")
    div.className = "fields"
    children.foreach(div.appendChild)
    div

  private def choice(label: String, values: Seq[(Int, String)], chosen: Int, enabled: Boolean)(
      change: Int => Unit
  ): dom.html.Element =
    val select = element("select").asInstanceOf[dom.html.Select]
    for (value, text) <- values do
      val option = element("option", text).asInstanceOf[dom.html.Option]
      option.value = value.toString
      option.selected = value == chosen
      select.appendChild(option)
    select.disabled = !enabled
    select.onchange = _ =>
      select.value.toIntOption.foreach(change)
      toGame()
    val wrap = element("label", label + " ")
    wrap.appendChild(select)
    wrap

  private def showRoom(state: RoomState): Unit =
    val first = state.players.headOption.contains(myName)
    val free = first && !state.playing
    val link = dom.window.location.href.takeWhile(_ != '#') + "#room=" + state.code
    val address = element("input").asInstanceOf[dom.html.Input]
    address.readOnly = true
    address.value = link
    address.size = math.min(link.length, 60)
    address.onfocus = _ => address.select()
    val invite = element("label", "Link for the others ")
    invite.appendChild(address)
    root.appendChild(row(element("b", s"Room ${state.code}"), invite))
    root.appendChild(element("p", "Players: " + state.players.mkString(", ")))
    if state.watchers.nonEmpty then
      root.appendChild(element("p", "Watching: " + state.watchers.mkString(", ")))
    val s = state.settings
    def numbers(range: Range): Seq[(Int, String)] = range.map(n => n -> n.toString)
    root.appendChild(
      row(
        choice("Bots", numbers(0 until Protocol.MaxPlayers), s.bots, free)(n =>
          send(Configure(s.copy(bots = n)))
        ),
        choice("Lives", numbers(1 to 9), s.lives, free)(n => send(Configure(s.copy(lives = n)))),
        choice("Victories", numbers(1 to 9), s.wins, free)(n => send(Configure(s.copy(wins = n)))),
        choice("Teams", Seq(0 -> "none", 2 -> "2 teams", 3 -> "3 teams"), s.teams, free)(n =>
          send(Configure(s.copy(teams = n)))
        ),
        button("Start the match", free)(send(Start)),
        button("Leave the room") {
          game.foreach(_.stop())
          game = None
          room = None
          send(Leave)
        }
      )
    )
    for id <- lastReplay do
      val again = dom.window.location.href.takeWhile(_ != '#') + "#replay=" + id
      val field = element("input").asInstanceOf[dom.html.Input]
      field.readOnly = true
      field.value = again
      field.size = math.min(again.length, 60)
      field.onfocus = _ => field.select()
      val label = element("label", "The last match again ")
      label.appendChild(field)
      val keep = element("a", "Keep the file").asInstanceOf[dom.html.Anchor]
      keep.href = s"replay/$id"
      keep.setAttribute("download", s"xblast-$id.xbr")
      root.appendChild(row(label, button("Watch it", !state.playing)(watch(id)), keep))
    val who =
      if state.playing then "A match is on."
      else if first then "You are the first player: you choose, and you start the match."
      else
        s"${state.players.headOption.getOrElse("The first player")} chooses, and starts the match."
    root.appendChild(element("p", who))

  private def showLobby(): Unit =
    val code = element("input").asInstanceOf[dom.html.Input]
    code.size = Protocol.CodeLength
    code.maxLength = Protocol.CodeLength
    code.setAttribute("autocomplete", "off")
    code.setAttribute("spellcheck", "false")
    val withCode = element("label", "Room code ")
    withCode.appendChild(code)
    root.appendChild(
      row(
        button("New room")(send(Create)),
        withCode,
        button("Enter") {
          val typed = code.value.trim.toUpperCase
          if Protocol.validCode(typed) then send(Enter(typed))
          else
            notice = "A room code has 6 letters or digits."
            render()
        },
        button("Disconnect")(disconnect())
      )
    )
    for state <- lobby do
      root.appendChild(
        element("p", s"Here now (${state.online.length}): " + state.online.mkString(", "))
      )
      for summary <- state.rooms do
        val players = if summary.players.isEmpty then "nobody" else summary.players.mkString(", ")
        val what = if summary.playing then " (a match is on: you can watch)" else ""
        root.appendChild(
          row(
            element("b", summary.code),
            element("span", players + what),
            button("Enter")(send(Enter(summary.code)))
          )
        )
      if state.rooms.isEmpty then root.appendChild(element("p", "No room is open."))

  /** Writes the part of the page about the games with others, from what is known now. */
  private def render(): Unit =
    root.replaceChildren()
    for playing <- replay do
      val names = playing.problem match
        case Some(why) => s"cannot be played: $why"
        case None      => if playing.finished then "is over" else "is on"
      val speeds = ReplayGame.Speeds.map { times =>
        button(s"${times}x", times != playing.speed) {
          playing.speed(times)
          render()
        }
      }
      val controls = Seq(
        element("b", "Replay"),
        element("span", names),
        button(if playing.paused then "Go on" else "Pause") {
          playing.pause()
          render()
        }
      ) ++ speeds :+ button("Stop") {
        endReplay()
        render()
      }
      root.appendChild(row(controls*))
      if playing.problem.isEmpty then
        def to(level: Int): Unit = play(playing.replay, level, playing.speed)
        root.appendChild(
          row(
            element("span", s"Level ${playing.level + 1} of ${playing.levelCount}"),
            button("Level before", playing.level > 0)(to(playing.level - 1)),
            button("This level again")(to(playing.level)),
            button("Next level", playing.level + 1 < playing.levelCount)(to(playing.level + 1))
          )
        )
    val title = element("b", "With others")
    if socket.isEmpty && known then
      root.appendChild(row(title, element("span", s"You are $myName"), button("Give up")(giveUp())))
    else if socket.isEmpty then
      root.appendChild(row(title, button(s"Connect as ${name()}")(connect())))
      for code <- wanted do
        root.appendChild(element("p", s"You have a link to the room $code: connect to go in."))
    else if !welcomed then root.appendChild(row(title, element("span", "Connecting...")))
    else
      val speed = delay.fold("")(ms => s", answer in $ms ms")
      root.appendChild(row(title, element("span", s"You are $myName$speed")))
      room match
        case Some(state) => showRoom(state)
        case None        => showLobby()
    if room.forall(!_.playing) then
      val file = element("input").asInstanceOf[dom.html.Input]
      file.`type` = "file"
      file.accept = ".xbr"
      file.onchange = _ => if file.files.length > 0 then open(file.files(0))
      val label = element("label", "Watch a replay file ")
      label.appendChild(file)
      root.appendChild(row(label))
    if notice.nonEmpty then
      val line = element("p", notice)
      line.className = "notice"
      root.appendChild(line)

  /** The visitor does not want to wait for the connection to come back. */
  private def giveUp(): Unit =
    over = true
    token = 0
    remember()
    reset()
    notice = "There is no connection to the server."
    render()

  locally {
    render()
    // for tests in the browser: the connection is lost
    dom.window.asInstanceOf[js.Dynamic].xblastCut =
      (() => socket.foreach(_.close())): js.Function0[Unit]
    // the link of a replay brought the visitor here
    Online.replayOf(dom.window.location.hash).foreach(watch)
    // the page was loaded again in the middle of something: back to it
    if wanted.isEmpty && remembered(name()) != 0 then connect()
    // a ping from time to time: the answer shows the delay, and the connection is not closed
    dom.window.setInterval(
      () => if welcomed then send(Ping((js.Date.now() % Online.Day).toInt)),
      Online.PingMillis
    )
    // the name on the button follows the settings
    dom.window.setInterval(() => if socket.isEmpty && !known then render(), 2000)
  }

object Online:
  val PingMillis = 5000.0
  val Day = 86400000.0

  /** how long to wait before each new try to connect, in milliseconds: 20 seconds in all, less than
    * the time for which the server keeps the place
    */
  val Attempts: Vector[Double] = Vector(300, 700, 1500, 2500, 5000, 10000)

  /** how often this page asks for the same match again */
  val MaxResyncs = 3

  /** in the storage of the tab: the token and the name of the player */
  val StorageKey = "xblast.session"

  /** The name of a replay in the part of the address after `#`, if there is one. */
  def replayOf(hash: String): Option[String] =
    val prefix = "#replay="
    Option
      .when(hash.startsWith(prefix))(hash.drop(prefix.length).toUpperCase)
      .filter(Protocol.validReplayId)

  /** The room code in the part of the address after `#`, if there is one. */
  def roomOf(hash: String): Option[String] =
    val prefix = "#room="
    Option
      .when(hash.startsWith(prefix))(hash.drop(prefix.length).toUpperCase)
      .filter(Protocol.validCode)
