package org.bruchez.olivier.xblast.client

import org.scalajs.dom

import org.bruchez.olivier.xblast.media.PlayerLook

/** The settings under the game: the fields of the page, and the storage of the browser.
  *
  * The keys and the way to stop change at once. The rest counts from the next new game.
  *
  * @param onStart
  *   called for a new game with the settings
  * @param toGame
  *   gives the keyboard back to the game
  */
final class SettingsPanel(keys: Keys, onStart: Settings => Unit, toGame: () => Unit):
  import SettingsPanel.*

  private def element[A <: dom.Element](id: String): A =
    dom.document.getElementById(id).asInstanceOf[A]

  private val name = element[dom.html.Input]("set-name")
  private val shape = element[dom.html.Select]("set-shape")
  private val bots = element[dom.html.Select]("set-bots")
  private val lives = element[dom.html.Select]("set-lives")
  private val wins = element[dom.html.Select]("set-wins")
  private val keyRows = element[dom.html.Element]("set-keys")
  private val walk = element[dom.html.Input]("set-walk")

  private var settings: Settings = load()

  /** The settings as they are now. */
  def current: Settings = settings

  private def load(): Settings =
    // the storage can be closed (private windows), and its text can come from anywhere
    try Option(dom.window.localStorage.getItem(StorageKey)).fold(Settings())(Settings.read)
    catch case _: Throwable => Settings()

  private def save(): Unit =
    try dom.window.localStorage.setItem(StorageKey, settings.write)
    catch case _: Throwable => ()

  private def options(select: dom.html.Select, values: Seq[String], chosen: String): Unit =
    select.replaceChildren()
    for value <- values do
      val option = dom.document.createElement("option").asInstanceOf[dom.html.Option]
      option.value = value
      option.textContent = value
      option.selected = value == chosen
      select.appendChild(option)

  private def number(select: dom.html.Select): Int = select.value.toIntOption.getOrElse(0)

  /** The fields, from the settings. */
  private def show(): Unit =
    name.value = settings.name
    options(shape, PlayerLook.Shapes, settings.shape)
    options(bots, (1 to Settings.MaxBots).map(_.toString), settings.bots.toString)
    options(lives, (1 to Settings.MaxLives).map(_.toString), settings.lives.toString)
    options(wins, (1 to Settings.MaxWins).map(_.toString), settings.wins.toString)
    walk.checked = settings.walkOn
    showKeys(None)

  /** The settings, from the fields. */
  private def read(): Unit =
    settings = settings
      .copy(
        name = name.value,
        shape = shape.value,
        bots = number(bots),
        lives = number(lives),
        wins = number(wins)
      )
      .clean
    save()

  /** One line per action: its keys, what it does, and a button to choose another key. The
    * actions come in parts, by where their keys work.
    *
    * @param choosing
    *   the action that waits for its new key
    */
  private def showKeys(choosing: Option[String]): Unit =
    keyRows.replaceChildren()
    val texts = Settings.Actions.toMap
    for
      (where, actions) <- Settings.Where
      (action, first) <- actions.zipWithIndex.map((action, i) => (action, i == 0))
    do
      if first then
        val part = dom.document.createElement("div")
        part.classList.add("where")
        part.textContent = where
        keyRows.append(part)
      val text = texts(action)
      val label = dom.document.createElement("b")
      val mine = settings.keys.getOrElse(action, Vector.empty)
      label.textContent =
        if mine.isEmpty then "no key" else mine.map(Settings.label).mkString(", or ")
      val what = dom.document.createElement("span")
      what.textContent = text
      val button = dom.document.createElement("button").asInstanceOf[dom.html.Button]
      if choosing.contains(action) then
        button.textContent = "Press a key (Esc to keep)"
        button.disabled = true
        button.classList.add("current")
      else
        button.textContent = "Change"
        button.onclick = _ => choose(action)
      keyRows.append(label, what, button)

  private def choose(action: String): Unit =
    showKeys(Some(action))
    toGame()
    keys.capture = Some { key =>
      settings = settings.bind(action, key)
      keys.bindings = settings.bindings
      save()
      showKeys(None)
    }

  for field <- Seq[dom.html.Element](name, shape, bots, lives, wins) do
    field.addEventListener("change", (_: dom.Event) => read())

  walk.addEventListener(
    "change",
    (_: dom.Event) =>
      settings = settings.copy(walkOn = walk.checked)
      keys.walkOn = settings.walkOn
      save()
      toGame()
  )

  element[dom.html.Button]("set-start").onclick = _ =>
    read()
    show()
    toGame()
    onStart(settings)

  element[dom.html.Button]("set-default-keys").onclick = _ =>
    keys.capture = None
    settings = settings.copy(keys = Settings.DefaultKeys).clean
    keys.bindings = settings.bindings
    save()
    showKeys(None)
    toGame()

  keys.bindings = settings.bindings
  keys.walkOn = settings.walkOn
  show()

object SettingsPanel:
  val StorageKey = "xblast.settings"
