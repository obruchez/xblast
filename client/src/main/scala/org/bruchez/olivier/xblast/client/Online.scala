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
import org.bruchez.olivier.xblast.sim.{LevelEdit, Rules}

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
  *   the name of the player in the settings: the first name that the fields show
  * @param onMatch
  *   a match starts: the local game must stop
  * @param toGame
  *   gives the keyboard back to the game; the page stays where it is
  * @param showGame
  *   a match or a replay takes the screen: the keyboard goes to the game, and the page too
  */
final class Online(
    stage: Stage,
    name: () => String,
    onMatch: () => Unit,
    toGame: () => Unit,
    showGame: () => Unit
):
  import ClientMessage.*
  import ServerMessage.*

  private val root = dom.document.getElementById("online")
  // under the game: the buttons of the replay that plays now
  private val replayBar = dom.document.getElementById("replay")
  // the part of the page about the replays
  private val replayPart = dom.document.getElementById("replays")

  private var socket: Option[dom.WebSocket] = None
  private var welcomed = false
  private var myName = ""
  private var lobby: Option[LobbyState] = None
  private var room: Option[RoomState] = None
  // the form for another password is shown
  private var changing = false
  // the name of the level that the first player gave to the room, if the room has one
  private var ownLevel: Option[String] = None
  private var game: Option[OnlineGame] = None
  private var notice = ""
  // the same for the replays: it is shown in their part of the page
  private var replayNotice = ""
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
  // with an account: the ranking of this player, the ranking list if it is shown, and what the
  // last match of the room did to the rankings
  private var account: Option[Standing] = None
  private var standings: Option[Vector[Standing]] = None
  private var ranked = Vector.empty[RankChange]
  // the visitor asked to connect as a guest, and the server has not answered yet
  private var asGuest = false
  // the members of the room whose connection is lost now
  private var away = Vector.empty[String]
  // the last games of a player of the ranking list, if they are shown
  private var history: Option[(String, Vector[PlayedGame])] = None
  // a login that the server has not answered yet: the name, the password, a new account or not
  private var credentials: Option[(String, String, Boolean)] = None
  // the name that the token of this tab was given for, when the page is loaded again
  private var resumeAs: Option[String] = None
  // the fields of the login: they stay the same when the page is written again
  private val userField = dom.document.createElement("input").asInstanceOf[dom.html.Input]
  private val passField = dom.document.createElement("input").asInstanceOf[dom.html.Input]
  // the field of the name of a guest, and the field of the room code: the same for the same reason
  private val guestField = dom.document.createElement("input").asInstanceOf[dom.html.Input]
  private val codeField = dom.document.createElement("input").asInstanceOf[dom.html.Input]
  // the list of the rooms: the same too, so it stays where the visitor scrolled it
  private val roomList = dom.document.createElement("div").asInstanceOf[dom.html.Element]
  roomList.className = "rooms"
  // the two fields for another password: kept too, the lobby can change while the visitor types
  private val oldField = secret("password", "current-password")
  private val freshField = secret("new-password", "new-password")
  // beside the title: what is known of the server and of the connection to it
  private val serverLine = dom.document.getElementById("server")
  // before the visitor connects: how many people and rooms the server has now
  private val nowLine = dom.document.createElement("p").asInstanceOf[dom.html.Element]
  private var askedNow = 0.0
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

  /** True when this visitor can start a match in the room: the first player, and no match on. */
  private def free(state: RoomState): Boolean =
    !state.playing && state.players.headOption.contains(myName)

  /** What the line above the game says when a match is over and its last picture stays: who
    * starts the next match, and how.
    */
  private def afterMatch(state: RoomState): String =
    if free(state) then s"${stage.keys.labels("bomb")} for a new match"
    else
      val host = state.players.headOption.getOrElse("The first player")
      s"The match is over: $host starts the next one"

  // after a match, the first player starts the next one with the bomb key too, as in a local
  // game: the button is under the game, and the eyes are on the game
  stage.keys.onBomb = () => if game.nonEmpty && room.exists(free) then send(Start)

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
        replayNotice = s"This replay cannot be played: ${problem.getMessage}."
        render()
    }

  /** Reads a replay file of the visitor, and plays it. */
  private def open(file: dom.File): Unit =
    if file.size > Replay.MaxBytes then
      replayNotice = "This replay cannot be played: the file is too large."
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
            replayNotice = s"This replay cannot be played: $why."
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
    replayNotice = ""
    replay = Some(new ReplayGame(stage, level, saved, () => render(), from, speed))
    showGame()
    render()

  private def send(message: ClientMessage): Unit =
    for s <- socket if s.readyState == dom.WebSocket.OPEN do
      s.send(byteArray2Int8Array(Codec.encode(message)).buffer)

  private def remember(): Unit =
    try
      if token == 0 then dom.window.sessionStorage.removeItem(Online.StorageKey)
      else dom.window.sessionStorage.setItem(Online.StorageKey, s"$token $myName")
    catch case _: Throwable => ()

  /** The name that the token of this tab was given for, if there is one. */
  private def stored: Option[String] =
    try
      Option(dom.window.sessionStorage.getItem(Online.StorageKey))
        .map(_.split(" ", 2))
        .collect { case Array(number, name) if number.toLongOption.exists(_ != 0) => name }
    catch case _: Throwable => None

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
    account = None
    closePassword()
    standings = None
    history = None
    ranked = Vector.empty
    credentials = None
    game.foreach(_.stop())
    game = None

  /** The visitor gave a name and a password: for an account that exists, or for a new one. */
  private def signIn(create: Boolean): Unit =
    val user = userField.value.trim
    val password = passField.value
    val problem =
      if !Protocol.validName(user) then
        Some("This name cannot be used: letters, digits, spaces and _ . - only, 16 at most.")
      else if password.isEmpty || password.length > Protocol.MaxPassword then
        Some("Give the password of the account.")
      else if create && password.length < Protocol.MinPassword then
        Some(s"A password has ${Protocol.MinPassword} characters or more.")
      else None
    problem match
      case Some(why) =>
        notice = why
        render()
      case None =>
        credentials = Some((user, password, create))
        passField.value = ""
        connect()

  private def connect(): Unit =
    val mine =
      if known then myName
      else credentials.map(_._1).orElse(resumeAs).getOrElse(guestField.value.trim)
    resumeAs = None
    if !Protocol.validName(mine) then
      notice = "This name cannot be used with others: letters, digits, spaces and _ . - only."
      render()
    else
      if !known then
        notice = ""
        token = if credentials.nonEmpty then 0 else remembered(mine)
      over = false
      myName = mine
      val location = dom.window.location
      val scheme = if location.protocol == "https:" then "wss://" else "ws://"
      val s = new dom.WebSocket(s"$scheme${location.host}/ws")
      s.binaryType = "arraybuffer"
      s.onopen = _ =>
        credentials match
          case Some((_, password, create)) if !known =>
            send(Login(Protocol.Version, Rules.Version, mine, password, create))
          case _ => send(Hello(Protocol.Version, Rules.Version, mine, token))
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
        // the name of a guest that worked is the name of the next time, in a new tab too
        if asGuest && credentials.isEmpty then keepGuestName(myName)
        asGuest = false
        credentials = None
        token = secret
        remember()
        if notice.startsWith("The connection is lost") then notice = ""
        wanted.foreach(code => send(Enter(code)))
        wanted = None
        render()
      case Refused(reason) =>
        notice = s"The server says: $reason."
        // a guest whose name is taken gets another one to try: two tabs of one browser start
        // with the same name
        if asGuest && reason == Protocol.NameTaken then
          guestField.value = freshName()
          notice += " Another name is in the field: connect again, or choose one."
        over = true
        asGuest = false
        credentials = None
        render()
      case Signed(standing) =>
        // the name is written the way the account has it
        account = Some(standing)
        myName = standing.name
        remember()
        render()
      case RoomLevel(name) =>
        ownLevel = Option.when(name.nonEmpty)(name)
        render()
      case PasswordChanged =>
        closePassword()
        notice = "The password is changed."
        render()
      case Standings(list) =>
        standings = Some(list)
        render()
      case Games(player, games) =>
        // only while the list is on the screen
        if standings.nonEmpty then history = Some((player, games))
        render()
      case Ranked(changes) =>
        ranked = changes
        // the list on the screen is old now
        if standings.nonEmpty then send(AskStandings)
        render()
      case Failed(reason) =>
        notice = s"The server says: $reason."
        render()
      case m: LobbyState =>
        // only somebody who is in no room gets this
        lobby = Some(m)
        room = None
        away = Vector.empty
        lastReplay = None
        ranked = Vector.empty
        game.foreach(_.stop())
        game = None
        render()
      case Away(names) =>
        away = names
        render()
      case m: RoomState =>
        // another room: nothing is known about its level yet
        if !room.exists(_.code == m.code) then
          ownLevel = None
          away = Vector.empty
        room = Some(m)
        // the match is over: its last picture stays until something else takes the screen
        if !m.playing then
          game.foreach(_.stop())
          resyncs = 0
          if game.nonEmpty then stage.status.textContent = afterMatch(m)
        render()
      case m: MatchStart =>
        onMatch()
        game.foreach(_.stop())
        notice = ""
        resyncing = false
        endReplay()
        game = Some(new OnlineGame(stage, level, m, send))
        showGame()
        render()
      case ReplaySaved(id) =>
        lastReplay = Some(id)
        render()
      case Pong(time) =>
        delay = Some(math.max(0, (js.Date.now() % Online.Day).toInt - time))
        // only this line: the rest of the page stays, with what the visitor does there
        showServer()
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

  /** The button of the next thing to do stands out. */
  private def main(button: dom.html.Element): dom.html.Element =
    button.classList.add("main")
    button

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

  /** The room of this visitor, in a box: a line with its code and its state, then one part per
    * question, each with its name on the left: who to invite, who is here, which match, which
    * level, and the last match.
    */
  private def showRoom(state: RoomState): Unit =
    val first = state.players.headOption.contains(myName)
    val free = this.free(state)
    val here = dom.window.location.href.takeWhile(_ != '#')
    val box = element("div")
    box.className = "room"
    val status = element("span", if state.playing then "Match on" else "Waiting")
    status.className = if state.playing then "state on" else "state"
    val head = element("div")
    head.className = "roomhead"
    Seq(
      element("b", s"Room ${state.code}"),
      status,
      button("Leave the room") {
        game.foreach(_.stop())
        game = None
        room = None
        send(Leave)
      }
    ).foreach(head.appendChild)
    box.appendChild(head)
    val parts = element("div")
    parts.className = "parts"
    box.appendChild(parts)
    def part(label: String, content: dom.Node*): Unit =
      val name = element("div", label)
      name.className = "label"
      val body = element("div")
      content.foreach(body.appendChild)
      parts.appendChild(name)
      parts.appendChild(body)
    def fixed(text: String): dom.html.Input =
      val field = element("input").asInstanceOf[dom.html.Input]
      field.readOnly = true
      field.value = text
      field.size = math.min(text.length, 48)
      field.onfocus = _ => field.select()
      field
    def people(names: Vector[String], host: Boolean): dom.html.Element =
      val list = element("div")
      list.className = "people"
      for (name, i) <- names.zipWithIndex do
        val lost = away.contains(name) && name != myName
        val text =
          if name == myName then s"$name (you)"
          else if lost then s"$name (connection lost)"
          else name
        val one = element("span", text)
        if host && i == 0 then one.classList.add("first")
        if lost then one.classList.add("away")
        list.appendChild(one)
      list
    def hint(text: String): dom.html.Element =
      val line = element("p", text)
      line.className = "hint"
      line

    val link = here + "#room=" + state.code
    val invite = Vector.newBuilder[dom.Node]
    invite += element("span", "The code")
    invite += element("b", state.code)
    invite += element("span", "or this link")
    invite += fixed(link)
    // the clipboard is there on a secure page only
    if !js.isUndefined(dom.window.navigator.asInstanceOf[js.Dynamic].clipboard) then
      val copy = element("button", "Copy").asInstanceOf[dom.html.Button]
      copy.onclick = _ =>
        dom.window.navigator.clipboard.writeText(link)
        copy.textContent = "Copied"
        toGame()
      invite += copy
    part("Invite", row(invite.result()*))

    val lost = (state.players ++ state.watchers).filter(n => away.contains(n) && n != myName)
    val wait = lost.headOption.toSeq.map { _ =>
      val who = if lost.length == 1 then s"${lost.head} has" else s"${lost.mkString(", ")} have"
      hint(
        s"$who no connection now. The place is kept for a short time: who connects again with " +
          "the same name gets it back."
      )
    }
    part("Players", (people(state.players, host = true) +: wait)*)
    if state.watchers.nonEmpty then part("Watching", people(state.watchers, host = false))

    val s = state.settings
    def numbers(range: Range): Seq[(Int, String)] = range.map(n => n -> n.toString)
    val settings = row(
      choice("Bots", numbers(0 until Protocol.MaxPlayers), s.bots, free)(n =>
        send(Configure(s.copy(bots = n)))
      ),
      choice("Lives", numbers(1 to 9), s.lives, free)(n => send(Configure(s.copy(lives = n)))),
      choice("Victories", numbers(1 to 9), s.wins, free)(n => send(Configure(s.copy(wins = n)))),
      choice("Teams", Seq(0 -> "none", 2 -> "2 teams", 3 -> "3 teams"), s.teams, free)(n =>
        send(Configure(s.copy(teams = n)))
      ),
      main(button("Start the match", free)(send(Start)))
    )
    val who =
      if state.playing then "A match is on: the next one can start when it is over."
      else if first then "You are the first player: you choose the match, and you start it."
      else
        val host = state.players.headOption.getOrElse("The first player")
        s"$host is the first player, chooses the match, and starts it."
    part("Match", settings, hint(who))

    // the level of the editor of this browser, if it can be played
    val mine = if free then Editor.storedLevel().filter(LevelEdit.problems(_).isEmpty) else None
    // nothing to say, and nothing to choose, without a level of the editor
    if ownLevel.nonEmpty || mine.nonEmpty then
      val level = Vector.newBuilder[dom.Node]
      level += element("span", ownLevel.fold("The levels of the game")(name => s"\"$name\""))
      if free then
        level += button("Play my level of the editor", mine.nonEmpty) {
          mine.foreach(text => send(SetLevel(text)))
        }
        level += button("Play the levels of the game", ownLevel.nonEmpty)(send(SetLevel("")))
      val notes = ownLevel.toSeq.map(_ =>
        hint("A level made with the level editor: its matches do not count for the ranking.")
      )
      part("Level", (row(level.result()*) +: notes)*)

    if lastReplay.nonEmpty || ranked.nonEmpty then
      val last = Vector.newBuilder[dom.Node]
      for id <- lastReplay do
        val keep = element("a", "Keep the file").asInstanceOf[dom.html.Anchor]
        keep.href = s"replay/$id"
        keep.setAttribute("download", s"xblast-$id.xbr")
        last += row(
          button("Watch it", !state.playing)(watch(id)),
          keep,
          element("span", "or this link"),
          fixed(here + "#replay=" + id)
        )
      if ranked.nonEmpty then
        val moves = ranked.map(c => s"${c.name} from ${c.before} to ${c.after}")
        last += hint("It counted for the ranking: " + moves.mkString(", "))
      part("Last match", last.result()*)

    root.appendChild(box)
    root.appendChild(row(listButton()))

  private def showLobby(): Unit =
    val withCode = element("label", "Room code ")
    withCode.appendChild(codeField)
    root.appendChild(
      row(
        main(button("New room")(send(Create))),
        element("span", "or"),
        withCode,
        button("Enter") {
          val typed = codeField.value.trim.toUpperCase
          if Protocol.validCode(typed) then
            codeField.value = ""
            send(Enter(typed))
          else
            notice = "A room code has 6 letters or digits."
            render()
        }
      )
    )
    val hint = element(
      "p",
      s"A match is played in a room. A room code has ${Protocol.CodeLength} letters or digits: " +
        "a player of the room gives it to you."
    )
    hint.className = "hint"
    root.appendChild(hint)
    for state <- lobby do
      if state.rooms.isEmpty then root.appendChild(element("p", "No room is open now."))
      else
        root.appendChild(element("p", s"Rooms open now (${state.rooms.length}):"))
        roomList.replaceChildren(roomTable(state.rooms))
        root.appendChild(roomList)
      root.appendChild(
        element("p", s"Connected now (${state.online.length}): " + state.online.mkString(", "))
      )
    root.appendChild(row(listButton()))

  /** The rooms of the server, one per line: the rooms that wait for players first, then the rooms
    * where a match is on. The order of the server stays inside each part, so a line does not jump.
    */
  private def roomTable(rooms: Vector[RoomSummary]): dom.html.Element =
    val table = element("table")
    table.appendChild(line("th", "Room", "Players", "", "State", ""))
    for summary <- rooms.sortBy(_.playing) do
      val tr = element("tr")
      def cell(kind: String, text: String): dom.html.Element =
        val td = element("td", text)
        td.classList.add(kind)
        tr.appendChild(td)
        td
      cell("code", summary.code)
      cell("count", s"${summary.players.length} of ${Protocol.MaxPlayers}")
      cell("names", summary.players.mkString(", "))
      val state = cell("state", if summary.playing then "Match on" else "Waiting")
      if summary.playing then state.classList.add("on")
      val go = if summary.playing then "Watch" else "Enter"
      cell("go", "").appendChild(button(go)(send(Enter(summary.code))))
      table.appendChild(tr)
    table

  private def listButton(): dom.html.Element =
    if standings.isEmpty then button("Ranking list")(send(AskStandings))
    else
      button("Hide the ranking list") {
        standings = None
        history = None
        render()
      }

  /** The ranking list: the official rankings, then the players with less than 10 games. */
  private def showStandings(list: Vector[Standing]): Unit =
    if list.isEmpty then root.appendChild(element("p", "Nobody has an account yet."))
    else
      val table = element("table")
      table.className = "ranking"
      table.appendChild(line("th", "", "Player", "Points", "Games", ""))
      val (official, others) = list.partition(_.official)
      def player(place: String, s: Standing): dom.html.Element =
        val tr = line("td", place, s.name, s.points.toString, s.games.toString)
        val cell = element("td")
        cell.appendChild(button("Games", s.games > 0)(send(AskGames(s.name))))
        tr.appendChild(cell)
        tr
      for (s, i) <- official.zipWithIndex do table.appendChild(player((i + 1).toString, s))
      for s <- others do
        val tr = player("", s)
        tr.className = "unofficial"
        table.appendChild(tr)
      root.appendChild(table)
      if others.nonEmpty then
        val games = Protocol.OfficialGames
        root.appendChild(element("p", s"A ranking is official after $games games that counted."))
      for (player, games) <- history do showGames(player, games)

  private def line(tag: String, cells: String*): dom.html.Element =
    val tr = element("tr")
    cells.foreach(cell => tr.appendChild(element(tag, cell)))
    tr

  /** The last games of a player that counted, with their replays. */
  private def showGames(player: String, games: Vector[PlayedGame]): Unit =
    root.appendChild(element("p", s"The last games of $player that counted:"))
    val table = element("table")
    table.className = "ranking"
    table.appendChild(line("th", "When", "Levels won", "Points of the game", "Ranking after", ""))
    for game <- games do
      val when = new js.Date(game.ended * 1000.0).toLocaleString()
      val tr = line("td", when, game.wins.toString, game.score.toString, game.after.toString)
      val cell = element("td")
      // the server keeps only the last replays: an old one can be gone
      for id <- game.replay do
        cell.appendChild(button("Watch it", room.forall(!_.playing))(watch(id)))
      tr.appendChild(cell)
      table.appendChild(tr)
    root.appendChild(table)

  /** The form for another password goes away, and nothing typed stays in it. */
  private def closePassword(): Unit =
    changing = false
    oldField.value = ""
    freshField.value = ""

  private def secret(name: String, complete: String): dom.html.Input =
    val field = dom.document.createElement("input").asInstanceOf[dom.html.Input]
    field.`type` = "password"
    field.size = 12
    field.maxLength = Protocol.MaxPassword
    field.name = name
    field.setAttribute("autocomplete", complete)
    field

  /** The fields for another password of the account. */
  private def passwordForm(): dom.html.Element =
    val form = element("form").asInstanceOf[dom.html.Form]
    form.className = "fields"
    val old = oldField
    val fresh = freshField
    val now = element("label", "Password now ")
    now.appendChild(old)
    val next = element("label", "New password ")
    next.appendChild(fresh)
    val change = element("button", "Change").asInstanceOf[dom.html.Button]
    change.`type` = "submit"
    val cancel = element("button", "Cancel").asInstanceOf[dom.html.Button]
    cancel.`type` = "button"
    cancel.onclick = _ =>
      closePassword()
      render()
    form.onsubmit = event =>
      event.preventDefault()
      if old.value.isEmpty then notice = "Give the password of the account."
      else if fresh.value.length < Protocol.MinPassword then
        notice = s"A password has ${Protocol.MinPassword} characters or more."
      else
        notice = ""
        send(ChangePassword(old.value, fresh.value))
      render()
    Seq(element("b", "Password"), now, next, change, cancel).foreach(form.appendChild)
    form

  /** One of the ways to connect: its name, its fields, and what it means. */
  private def way(title: String, form: dom.html.Element, meaning: String): dom.html.Element =
    val box = element("div")
    box.className = "way"
    Seq(element("b", title), form, element("p", meaning)).foreach(box.appendChild)
    box

  /** Asks the server how many people and rooms it has: only while the visitor is not connected (the
    * lobby says it after that), and only while the page is on the screen.
    */
  private def askNow(): Unit =
    if socket.isEmpty && !dom.document.hidden then
      askedNow = js.Date.now()
      dom
        .fetch("now")
        .toFuture
        .flatMap(answer => answer.text().toFuture.map(text => if answer.ok then text else ""))
        .onComplete {
          case Success(text) => nowLine.textContent = Online.nowLine(text).getOrElse("")
          case Failure(_)    => nowLine.textContent = ""
        }

  /** The name that the field of a guest starts with: the last name that this browser connected
    * with as a guest, or the name of the local game if the visitor chose one, or a name of two
    * words that is kept for the next time. Never the default name of the local game: two visitors
    * who keep it cannot both connect.
    */
  private def guestName(): String =
    def stored: Option[String] =
      try Option(dom.window.localStorage.getItem(Online.GuestKey)).filter(Protocol.validName)
      catch case _: Throwable => None
    stored
      .orElse(Some(name()).filter(n => n != Settings.DefaultName && Protocol.validName(n)))
      .getOrElse {
        val fresh = freshName()
        keepGuestName(fresh)
        fresh
      }

  private def freshName(): String = Nicknames.pick(n => (js.Math.random() * n).toInt)

  private def keepGuestName(name: String): Unit =
    try dom.window.localStorage.setItem(Online.GuestKey, name)
    catch case _: Throwable => ()

  /** The field for the name of a guest. */
  private def guestForm(): dom.html.Element =
    val form = element("form").asInstanceOf[dom.html.Form]
    form.className = "fields"
    if guestField.value.isEmpty then guestField.value = guestName()
    val guest = element("label", "Name ")
    guest.appendChild(guestField)
    val go = element("button", "Connect").asInstanceOf[dom.html.Button]
    go.`type` = "submit"
    form.onsubmit = event =>
      event.preventDefault()
      asGuest = true
      connect()
      toGame()
    Seq(guest, main(go)).foreach(form.appendChild)
    way(
      "As a guest",
      form,
      "Nothing to create: choose a name, and connect. The matches of a guest do not count for " +
        "the ranking."
    )

  /** The fields for the name and the password of an account. */
  private def accountForm(): dom.html.Element =
    val form = element("form").asInstanceOf[dom.html.Form]
    form.className = "fields"
    // the default name of the local game is not a name for an account
    if userField.value.isEmpty && name() != Settings.DefaultName then userField.value = name()
    val user = element("label", "Name ")
    user.appendChild(userField)
    val pass = element("label", "Password ")
    pass.appendChild(passField)
    val enter = element("button", "Log in").asInstanceOf[dom.html.Button]
    enter.`type` = "submit"
    val make = element("button", "New account").asInstanceOf[dom.html.Button]
    make.`type` = "button"
    make.onclick = _ => signIn(create = true)
    form.onsubmit = event =>
      event.preventDefault()
      signIn(create = false)
    // the two buttons stay on the same line
    val buttons = element("span")
    buttons.className = "together"
    Seq(main(enter), make).foreach(buttons.appendChild)
    Seq(user, pass, buttons).foreach(form.appendChild)
    way(
      "With an account",
      form,
      "A match between players with accounts counts for the ranking. No account yet? Choose a " +
        s"name and a password (${Protocol.MinPassword} characters or more), then New account."
    )

  /** Writes the part of the page about the games with others, from what is known now. */
  private def render(): Unit =
    // a field that stays the same keeps the keyboard, if it had it
    val held = Option(dom.document.activeElement).filter(root.contains)
    // the list of the rooms stays where it was scrolled: it is out of the page for a moment
    val scrolled = roomList.scrollTop
    showServer()
    root.replaceChildren()
    replayBar.replaceChildren()
    replayPart.replaceChildren()
    write()
    writeReplays()
    if root.contains(roomList) then roomList.scrollTop = scrolled
    for field <- held if root.contains(field) do
      field.asInstanceOf[dom.html.Element].focus(new dom.FocusOptions { preventScroll = true })

  /** The server of this page, the state of the connection, and the delay of an answer. */
  private def showServer(): Unit =
    val state =
      if socket.isEmpty && known then "connection lost, trying again"
      else if socket.isEmpty then "not connected"
      else if !welcomed then "connecting"
      else "connected" + delay.fold("")(ms => s", answer in $ms ms")
    serverLine.textContent = s"Server ${dom.window.location.host}: $state"
    serverLine.classList.toggle("on", welcomed)

  private def meText: String =
    val points = account.fold(", a guest") { a =>
      val games = if a.official then "" else s" (${a.games} of ${Protocol.OfficialGames} games)"
      s", ${a.points} points$games"
    }
    s"You are $myName$points"

  private def write(): Unit =
    // first, where the visitor looks after a click
    if notice.nonEmpty then
      val line = element("p", notice)
      line.className = "notice"
      root.appendChild(line)
    for playing <- replay do
      val names = playing.problem match
        case Some(why) => s"cannot be played: $why"
        case None      => if playing.finished then "is over" else "is on"
      val speeds = ReplayGame.Speeds.map { times =>
        val choice = button(s"${times}x", times != playing.speed) {
          playing.speed(times)
          render()
        }
        if times == playing.speed then choice.classList.add("current")
        choice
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
      replayBar.appendChild(row(controls*))
      if playing.problem.isEmpty then
        def to(level: Int): Unit = play(playing.replay, level, playing.speed)
        replayBar.appendChild(
          row(
            element("span", s"Level ${playing.level + 1} of ${playing.levelCount}"),
            button("Level before", playing.level > 0)(to(playing.level - 1)),
            button("This level again")(to(playing.level)),
            button("Next level", playing.level + 1 < playing.levelCount)(to(playing.level + 1))
          )
        )
    if socket.isEmpty && known then
      root.appendChild(row(element("span", s"You are $myName"), button("Give up")(giveUp())))
    else if socket.isEmpty then
      root.appendChild(nowLine)
      if js.Date.now() - askedNow > Online.NowMillis / 2 then askNow()
      for code <- wanted do
        root.appendChild(element("p", s"You have a link to the room $code: connect to go in."))
      root.appendChild(element("p", "To play with others, connect first. There are two ways:"))
      val ways = element("div")
      ways.className = "ways"
      ways.appendChild(guestForm())
      ways.appendChild(accountForm())
      root.appendChild(ways)
    else if !welcomed then root.appendChild(element("p", "Connecting..."))
    else
      val me = element("span", meText)
      val top = Vector.newBuilder[dom.Node]
      top += me
      if account.nonEmpty && !changing then
        top += button("Change the password") {
          changing = true
          render()
        }
      if room.isEmpty then top += button("Disconnect")(disconnect())
      root.appendChild(row(top.result()*))
      if account.nonEmpty && changing then root.appendChild(passwordForm())
      room match
        case Some(state) => showRoom(state)
        case None        => showLobby()
      standings.foreach(showStandings)

  /** Writes the part of the page about the replays. */
  private def writeReplays(): Unit =
    if replayNotice.nonEmpty then
      val line = element("p", replayNotice)
      line.className = "notice"
      replayPart.appendChild(line)
    replayPart.appendChild(
      element(
        "p",
        "A replay is a match that was kept: it plays again on the screen of the game. The room " +
          "gives a link and a file after each match, and the ranking list has the games of each " +
          "player."
      )
    )
    if room.forall(!_.playing) then
      val file = element("input").asInstanceOf[dom.html.Input]
      file.`type` = "file"
      file.accept = ".xbr"
      file.onchange = _ => if file.files.length > 0 then open(file.files(0))
      val label = element("label", "Watch a replay file ")
      label.appendChild(file)
      replayPart.appendChild(row(label))
    else replayPart.appendChild(element("p", "A match is on in your room: no replay now."))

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
    codeField.size = Protocol.CodeLength
    codeField.maxLength = Protocol.CodeLength
    codeField.placeholder = "ABC123"
    codeField.setAttribute("autocomplete", "off")
    codeField.setAttribute("spellcheck", "false")
    guestField.size = 12
    guestField.maxLength = Protocol.MaxName
    guestField.setAttribute("autocomplete", "off")
    guestField.setAttribute("spellcheck", "false")
    // a nickname: password managers have nothing to fill here
    for mark <- Seq("data-1p-ignore", "data-bwignore") do guestField.setAttribute(mark, "")
    guestField.setAttribute("data-lpignore", "true")
    guestField.setAttribute("data-form-type", "other")
    userField.size = 10
    userField.maxLength = Protocol.MaxName
    userField.name = "username"
    userField.setAttribute("autocomplete", "username")
    userField.setAttribute("spellcheck", "false")
    passField.`type` = "password"
    passField.size = 10
    passField.maxLength = Protocol.MaxPassword
    passField.name = "password"
    passField.setAttribute("autocomplete", "current-password")
    // the page was loaded again in the middle of something: back to it
    if wanted.isEmpty then
      resumeAs = stored
      if resumeAs.nonEmpty then connect()
    // a ping from time to time: the answer shows the delay, and the connection is not closed
    dom.window.setInterval(
      () => if welcomed then send(Ping((js.Date.now() % Online.Day).toInt)),
      Online.PingMillis
    )
    dom.window.setInterval(() => askNow(), Online.NowMillis)
    // a page that comes back to the screen does not wait for the next turn
    dom.document.addEventListener("visibilitychange", (_: dom.Event) => askNow())
  }

object Online:
  val PingMillis = 5000.0

  /** how often a visitor who is not connected asks the server how many people it has */
  val NowMillis = 15000.0

  /** The line for a visitor who is not connected, from the answer of the server to `GET /now`;
    * nothing if the answer is not what it should be.
    */
  def nowLine(answer: String): Option[String] =
    def number(name: String): Option[Int] =
      (s"\"$name\":(\\d{1,6})").r.findFirstMatchIn(answer).map(_.group(1).toInt)
    for
      players <- number("players")
      rooms <- number("rooms")
      waiting <- number("waiting")
    yield
      if players == 0 then "Nobody is on the server now."
      else
        val people = if players == 1 then "1 player" else s"$players players"
        val places =
          if rooms == 0 then "no room"
          else
            val all = if rooms == 1 then "1 room" else s"$rooms rooms"
            s"$all ($waiting waiting for players)"
        s"Now on the server: $people, $places."
  val Day = 86400000.0

  /** how long to wait before each new try to connect, in milliseconds: 20 seconds in all, less than
    * the time for which the server keeps the place
    */
  val Attempts: Vector[Double] = Vector(300, 700, 1500, 2500, 5000, 10000)

  /** how often this page asks for the same match again */
  val MaxResyncs = 3

  /** in the storage of the tab: the token and the name of the player */
  val StorageKey = "xblast.session"

  /** where the browser keeps the name of the visitor as a guest */
  val GuestKey = "xblast.guest"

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
