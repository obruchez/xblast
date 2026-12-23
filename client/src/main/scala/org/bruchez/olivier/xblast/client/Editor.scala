package org.bruchez.olivier.xblast.client

import scala.scalajs.js
import scala.scalajs.js.typedarray.{ArrayBuffer, Int8Array, Uint8Array}

import org.scalajs.dom

import org.bruchez.olivier.xblast.media.PlayerLook
import org.bruchez.olivier.xblast.sim.{Game, GameSetup, Geom, LevelConfig, LevelEdit, ScoreBoard}

/** The level editor: the map is drawn as the game draws it, a click changes a square, and the level
  * can be tried at once against the bots.
  *
  * The text of the level file is what is edited: the lines that the editor has no field for are
  * kept as they are.
  *
  * @param stopGames
  *   stops the game that uses the canvas
  * @param tryLevel
  *   starts a local game with this level only
  */
final class Editor(stage: Stage, stopGames: () => Unit, tryLevel: LevelConfig => Unit):
  import Editor.*
  import stage.{frame, painter, screen, status}

  private val root = dom.document.getElementById("editor").asInstanceOf[dom.html.Element]
  private val canvas = dom.document.getElementById("screen").asInstanceOf[dom.html.Canvas]

  // the level that is edited, if the editor is open
  private var text: Option[String] = None
  // the canvas shows the editor, not a game
  private var active = false
  private var tool: Tool = Tool.Square('X')
  // what a file that could not be read says
  private var notice = ""
  // the paragraph with what is wrong with the level
  private var verdict: Option[dom.html.Element] = None
  // the levels before the last changes, the latest first
  private var before = List.empty[String]
  private var undoButton: Option[dom.html.Button] = None

  private def remember(next: String): Unit =
    for old <- text if old != next do before = (old :: before).take(MaxUndo)
    undoButton.foreach(_.disabled = before.isEmpty)

  private def store(level: String): Unit =
    try dom.window.localStorage.setItem(StorageKey, level)
    catch case _: Throwable => ()

  /** A game takes the canvas: the editor stays open, but draws nothing. */
  def leave(): Unit =
    if active then
      active = false
      render()

  private def open(level: String): Unit =
    stopGames()
    remember(level)
    text = Some(level)
    active = true
    notice = ""
    store(level)
    render()
    draw()

  /** The level is another one: it is kept, drawn, and checked again. */
  private def change(level: String): Unit =
    remember(level)
    text = Some(level)
    store(level)
    draw()
    judge()

  // ---- the canvas -----------------------------------------------------------------------------

  /** The map as the game shows it before the level starts, with marks for what a game hides. */
  private def draw(): Unit =
    for level <- text if active do
      LevelConfig.parse(level) match
        case Left(why) =>
          status.textContent = s"The level cannot be shown: $why"
        case Right(config) =>
          status.textContent = "Level editor"
          painter.level(config.blocks)
          painter.players(Vector.tabulate(ScoreBoard.DefaultPlayers)(PlayerLook.defaults))
          val players = math.min(config.startPositions.length, config.playersAllowed)
          val game = new Game(config, GameSetup(Vector.fill(players)(0), 1), 1)
          game.levelIntro()
          painter.paint(game.display, frame)
          screen.show(frame, painter.texts(game.display), Vector.empty)
          val squares =
            for
              y <- 0 until Geom.MazeH
              x <- 0 until Geom.MazeW
              mark <- Marks.get(config.rows(y)(x))
            yield (x * Geom.BlockWidth + 2, y * Geom.BlockHeight + 2, mark)
          val starts = config.startPositions.zipWithIndex.collect {
            case ((x, y), player) if x < Geom.MazeW && y < Geom.MazeH =>
              (x * Geom.BlockWidth + 2, y * Geom.BlockHeight + 26, (player + 1).toString)
          }
          screen.labels(squares ++ starts)

  /** The square of the map under the mouse. */
  private def square(event: dom.MouseEvent): Option[(Int, Int)] =
    val box = canvas.getBoundingClientRect()
    if box.width <= 0 || box.height <= 0 then None
    else
      // in the pixels of the canvas, whatever its size on the page
      val x = ((event.clientX - box.left) * canvas.width / box.width / Geom.BlockWidth).toInt
      val y = ((event.clientY - box.top) * canvas.height / box.height / Geom.BlockHeight).toInt
      Option.when(x >= 0 && x < Geom.MazeW && y >= 0 && y < Geom.MazeH)((x, y))

  private def paint(event: dom.MouseEvent): Unit =
    for
      level <- text
      if active
      (x, y) <- square(event)
    do
      val changed = tool match
        case Tool.Square(tile)  => LevelEdit.setTile(level, x, y, tile)
        case Tool.Start(player) => LevelEdit.setStart(level, player, x, y)
      if changed != level then change(changed)

  canvas.addEventListener(
    "mousedown",
    (event: dom.MouseEvent) =>
      if active && event.button == 0 then
        event.preventDefault()
        paint(event)
  )
  canvas.addEventListener(
    "mousemove",
    (event: dom.MouseEvent) => if active && (event.buttons & 1) != 0 then paint(event)
  )

  // ---- the page -------------------------------------------------------------------------------

  private def element(tag: String, content: String = ""): dom.html.Element =
    val e = dom.document.createElement(tag).asInstanceOf[dom.html.Element]
    if content.nonEmpty then e.textContent = content
    e

  private def button(label: String, enabled: Boolean = true)(action: => Unit): dom.html.Element =
    val b = element("button", label).asInstanceOf[dom.html.Button]
    b.disabled = !enabled
    b.onclick = _ => action
    b

  private def row(children: dom.Node*): dom.html.Element =
    val div = element("div")
    div.className = "fields"
    children.foreach(div.appendChild)
    div

  private def labelled(label: String, field: dom.Node): dom.html.Element =
    val l = element("label", label + " ")
    l.appendChild(field)
    l

  private def current(section: String, key: String): String =
    text.flatMap(LevelEdit.value(_, section, key)).getOrElse("")

  /** A field for one value of the level file. */
  private def input(
      section: String,
      key: String,
      size: Int,
      number: Boolean,
      most: Int = 255
  ): dom.html.Input =
    val field = element("input").asInstanceOf[dom.html.Input]
    field.`type` = if number then "number" else "text"
    if number then
      field.min = "0"
      field.max = most.toString
    else
      field.size = size
      field.maxLength = 60
    field.setAttribute("autocomplete", "off")
    field.value = current(section, key)
    field.oninput = _ =>
      text.foreach(level => change(LevelEdit.set(level, section, key, field.value)))
    field

  private def choice(section: String, key: String, values: Seq[String]): dom.html.Select =
    val select = element("select").asInstanceOf[dom.html.Select]
    val chosen = current(section, key)
    // no value: what the game takes then; a value of the file that the list does not have stays
    // a choice
    val all = "" +: (if values.contains(chosen) || chosen.isEmpty then values else chosen +: values)
    for value <- all do
      val label = if value.isEmpty then "(default)" else value
      val option = element("option", label).asInstanceOf[dom.html.Option]
      option.value = value
      option.selected = value == chosen
      select.appendChild(option)
    select.onchange = _ =>
      text.foreach(level => change(LevelEdit.set(level, section, key, select.value)))
    select

  /** What is wrong with the level, under the fields. */
  private def judge(): Unit =
    for
      paragraph <- verdict
      level <- text
    do
      val problems = LevelEdit.problems(level)
      paragraph.className = if problems.isEmpty then "" else "notice"
      paragraph.textContent =
        if problems.isEmpty then "The level can be played."
        else "The level cannot be played: " + problems.mkString("; ") + "."

  private def fileName: String =
    val name = current("info", "name").filter(c => c.isLetterOrDigit || c == '-' || c == '_')
    (if name.isEmpty then "level" else name.take(40)) + ".xal"

  /** The level as a file of the computer. A level file has one byte per character. */
  private def keep(): Unit =
    for level <- text do
      val bytes = new Uint8Array(level.length)
      for i <- 0 until level.length do bytes(i) = (level.charAt(i) & 0xff).toShort
      val blob = new dom.Blob(js.Array(bytes), new dom.BlobPropertyBag { `type` = "text/plain" })
      val url = dom.URL.createObjectURL(blob)
      val link = element("a").asInstanceOf[dom.html.Anchor]
      link.href = url
      link.setAttribute("download", fileName)
      link.click()
      dom.URL.revokeObjectURL(url)

  private def read(file: dom.File): Unit =
    if file.size > LevelEdit.MaxBytes then
      notice = "This file is too large for a level."
      render()
    else
      val reader = new dom.FileReader()
      reader.onload = _ =>
        val bytes = new Int8Array(reader.result.asInstanceOf[ArrayBuffer])
        val level = new String(Array.tabulate(bytes.length)(i => (bytes(i) & 0xff).toChar))
        // a file that is not a level does not take the place of the level that is edited
        LevelConfig.parse(level) match
          case Right(_)  => open(level)
          case Left(why) =>
            notice = s"This file is not a level: $why."
            render()
      reader.readAsArrayBuffer(file)

  private def original(name: String): Unit =
    stage.levels.file(name).foreach(bytes => open(new String(bytes, "ISO-8859-1")))

  private def render(): Unit =
    root.replaceChildren()
    verdict = None
    text match
      case None =>
        root.appendChild(
          row(button("Level editor")(open(storedLevel().getOrElse(LevelEdit.Empty))))
        )
      case Some(_) =>
        val title = element("b", "Level editor")
        val from = element("select").asInstanceOf[dom.html.Select]
        from.appendChild(element("option", "a level of the original"))
        for name <- stage.levelNames.sorted do
          val option = element("option", name.stripSuffix(".xal")).asInstanceOf[dom.html.Option]
          option.value = name
          from.appendChild(option)
        from.onchange = _ => if from.selectedIndex > 0 then original(from.value)
        val file = element("input").asInstanceOf[dom.html.Input]
        file.`type` = "file"
        file.accept = ".xal"
        file.onchange = _ => if file.files.length > 0 then read(file.files(0))
        val undo = button("Undo", before.nonEmpty) {
          before match
            case last :: rest =>
              before = rest
              text = Some(last)
              store(last)
              render()
              draw()
            case Nil => ()
        }
        undoButton = Some(undo.asInstanceOf[dom.html.Button])
        root.appendChild(
          row(
            title,
            undo,
            button("New level")(open(LevelEdit.Empty)),
            labelled("Start from", from),
            labelled("Open a file", file),
            button("Keep the file")(keep())
          )
        )
        if !active then
          root.appendChild(
            row(
              element("span", "A game is on."),
              button("Back to the editor")(text.foreach(open)),
              button("Close the editor") {
                text = None
                render()
              }
            )
          )
        else
          val tools = Tools.map { (label, choice) =>
            button(label, choice != tool) {
              tool = choice
              render()
            }
          }
          root.appendChild(row((element("span", "Click on the map to put:") +: tools)*))
          root.appendChild(
            row(
              labelled("Name", input("info", "name", 20, number = false)),
              labelled("Author", input("info", "author", 20, number = false)),
              labelled("Hint", input("info", "hint", 30, number = false))
            )
          )
          root.appendChild(
            row(
              labelled("Shrink", choice("shrink", "type", LevelConfig.shrinkTable.words)),
              labelled("Special extra", choice("func", "extra", LevelConfig.extraNames)),
              labelled("Bombs", input("player", "bombs", 3, number = true)),
              labelled("Range", input("player", "range", 3, number = true))
            )
          )
          root.appendChild(
            row(
              element("span", "Chances in percent that a block hides:"),
              labelled("a bomb", input("map", "probBomb", 3, number = true, most = 100)),
              labelled("a range", input("map", "probRange", 3, number = true, most = 100)),
              labelled("an illness", input("map", "probVirus", 3, number = true, most = 100)),
              labelled(
                "the special extra",
                input("map", "probSpecial", 3, number = true, most = 100)
              ),
              labelled("a hidden bomb", input("map", "probHidden", 3, number = true, most = 100))
            )
          )
          val players = element("select").asInstanceOf[dom.html.Select]
          val allowed = text.flatMap(LevelConfig.parse(_).toOption).fold(6)(_.playersAllowed)
          for n <- 2 to Geom.MaxPlayer do
            val option = element("option", s"2 to $n").asInstanceOf[dom.html.Option]
            option.value = n.toString
            option.selected = n == allowed
            players.appendChild(option)
          players.onchange = _ =>
            text.foreach(level => change(LevelEdit.setPlayers(level, players.value.toInt)))
          val look = element("select").asInstanceOf[dom.html.Select]
          look.appendChild(element("option", "a level of the original"))
          for name <- stage.levelNames.sorted do
            val option = element("option", name.stripSuffix(".xal")).asInstanceOf[dom.html.Option]
            option.value = name
            look.appendChild(option)
          look.onchange = _ =>
            for
              level <- text
              if look.selectedIndex > 0
              bytes <- stage.levels.file(look.value)
            do change(LevelEdit.copySection(level, new String(bytes, "ISO-8859-1"), "graphics"))
          root.appendChild(
            row(
              labelled("Players", players),
              labelled("Extras come back", choice("map", "extraDistribution", Distributions)),
              labelled("Special key", choice("func", "key", LevelConfig.keyNames)),
              labelled("Blocks like in", look)
            )
          )
          root.appendChild(
            row(
              labelled("Bomb", choice("bombs", "default", BombTypes)),
              labelled("Special bomb", choice("bombs", "special", BombTypes)),
              labelled("Hidden bomb", choice("bombs", "hidden", BombTypes)),
              labelled("Fuse", choice("bombs", "fuseTime", LevelConfig.fuseTimeTable.words)),
              labelled("Bombs go", choice("bombs", "direction", LevelConfig.bombDirTable.words))
            )
          )
          root.appendChild(
            row(
              element("span", "A bomb that moves and hits"),
              labelled("a bomb:", choice("bombs", "bombClick", LevelConfig.bombClickNames)),
              labelled("a wall:", choice("bombs", "wallClick", LevelConfig.bombClickNames)),
              labelled("a player:", choice("bombs", "playerClick", LevelConfig.bombClickNames))
            )
          )
          val paragraph = element("p")
          verdict = Some(paragraph)
          root.appendChild(paragraph)
          judge()
          val playable = text.exists(LevelEdit.problems(_).isEmpty)
          root.appendChild(
            row(
              button("Try it", playable) {
                for
                  level <- text
                  config <- LevelConfig.parse(level).toOption
                do
                  active = false
                  render()
                  tryLevel(config)
              },
              button("Close the editor") {
                text = None
                active = false
                render()
                stopGames()
              }
            )
          )
        if notice.nonEmpty then
          val p = element("p", notice)
          p.className = "notice"
          root.appendChild(p)

  // for tests in the browser: the text of the level, and a square of the map changed
  dom.window.asInstanceOf[js.Dynamic].xblastEditor = ((
      () =>
        js.Dynamic.literal(
          open = text.nonEmpty,
          active = active,
          text = text.getOrElse(""),
          problems = js.Array(text.fold(Vector.empty[String])(LevelEdit.problems)*)
        )
  ): js.Function0[js.Any])

  render()

object Editor:
  val StorageKey = "xblast.editor.level"

  /** the changes that can be taken back */
  val MaxUndo = 200

  /** the kinds of bomb of a level; a snipe bomb stops the original game, and "default" is not a
    * kind
    */
  val BombTypes: Vector[String] =
    LevelConfig.bombTypeTable.words.filter(word => word != "snipe" && word != "default")

  /** how the extras come back when a player dies */
  val Distributions: Vector[String] = LevelConfig.distribExtraTable.words

  /** The level that the editor of this browser keeps, if there is one. */
  def storedLevel(): Option[String] =
    try Option(dom.window.localStorage.getItem(StorageKey)).filter(_.length <= LevelEdit.MaxBytes)
    catch case _: Throwable => None

  /** What a click on the map puts there. */
  enum Tool:
    case Square(tile: Char)

    /** the start of a player, counted from 0 */
    case Start(player: Int)

  val Tools: Vector[(String, Tool)] = Vector(
    "Floor" -> Tool.Square('_'),
    "Wall" -> Tool.Square('B'),
    "Rising wall" -> Tool.Square('R'),
    "Block" -> Tool.Square('X'),
    "Bomb extra" -> Tool.Square('b'),
    "Range extra" -> Tool.Square('r'),
    "Illness" -> Tool.Square('s'),
    "Special extra" -> Tool.Square('q'),
    "Hidden bomb" -> Tool.Square('e'),
    "Void" -> Tool.Square('v'),
    "Background" -> Tool.Square('V')
  ) ++ Vector.tabulate(Geom.MaxPlayer)(player => s"Start ${player + 1}" -> Tool.Start(player))

  /** The squares that look like others in a game, with a word for the editor. */
  val Marks: Map[Char, String] = Map(
    'R' -> "rising",
    'e' -> "hidden",
    'v' -> "void",
    'V' -> "back"
  )
