package org.bruchez.olivier.xblast.client

import org.bruchez.olivier.xblast.media.PlayerLook

/** What the player chooses for a local game. The browser keeps it as a short text (`write` and
  * `Settings.read`).
  *
  * @param keys
  *   the keys of each action of `Settings.Actions`, by their names (see `Settings.key`)
  * @param walkOn
  *   as in the original: the player walks until the stop key; if not, releasing a walk key stops
  *   the player
  */
final case class Settings(
    name: String = Settings.DefaultName,
    shape: String = PlayerLook.Shapes.head,
    bots: Int = 3,
    lives: Int = 3,
    wins: Int = 3,
    keys: Map[String, Vector[String]] = Settings.DefaultKeys,
    walkOn: Boolean = false
):
  import Settings.*

  def players: Int = bots + 1

  /** The same settings with every value in its range: what is unknown or out of range becomes the
    * default, and a key serves one action only.
    */
  def clean: Settings =
    val shortName = name.filter(c => c >= ' ' && c != 127).trim.take(MaxName).trim
    // an action with no keys given (settings kept before the action was there) takes its default
    // keys, but not a key that the player gave to another action
    val chosen = keys.values.flatten.map(_.trim.toLowerCase).toSet
    var used = Set.empty[String]
    val cleanKeys = ActionNames.map { action =>
      val mine = keys
        .getOrElse(action, DefaultKeys(action).filterNot(chosen))
        .map(_.trim.toLowerCase)
        .filter(k => k.nonEmpty && !k.exists(_.isWhitespace) && k != Cancel)
        .distinct
        .filterNot(used)
      used ++= mine
      action -> mine
    }.toMap
    Settings(
      if shortName.isEmpty then DefaultName else shortName,
      if PlayerLook.Shapes.contains(shape) then shape else PlayerLook.Shapes.head,
      if bots >= 1 && bots <= MaxBots then bots else 3,
      if lives >= 1 && lives <= MaxLives then lives else 3,
      if wins >= 1 && wins <= MaxWins then wins else 3,
      cleanKeys,
      walkOn
    )

  /** The action of each key. */
  def bindings: Map[String, String] =
    for (action, mine) <- keys; key <- mine yield key -> action

  /** This key, and only this key, for the action: the other actions lose it. */
  def bind(action: String, key: String): Settings =
    if !ActionNames.contains(action) || key == Cancel then this
    else
      copy(keys = clean.keys.map { (other, mine) =>
        other -> (if other == action then Vector(key) else mine.filter(_ != key))
      }).clean

  /** One line per value. */
  def write: String =
    val c = clean
    val lines = Vector(
      s"name=${c.name}",
      s"shape=${c.shape}",
      s"bots=${c.bots}",
      s"lives=${c.lives}",
      s"wins=${c.wins}",
      s"walk=${if c.walkOn then "key" else "release"}"
    ) ++ ActionNames.map(action => s"key.$action=${c.keys(action).mkString(" ")}")
    lines.mkString("\n")

object Settings:

  val DefaultName = "You"
  val MaxName = 10
  val MaxBots = 5
  val MaxLives = 9
  val MaxWins = 9

  /** the key that gives up the choice of a key: it cannot be an action */
  val Cancel = "escape"

  /** The actions, with what the page says about each. */
  val Actions: Vector[(String, String)] = Vector(
    "up" -> "walk up",
    "left" -> "walk left",
    "down" -> "walk down",
    "right" -> "walk right",
    "stop" -> "stop walking",
    "bomb" -> "drop a bomb; start a level, and go on after it",
    "special" -> "special key (remote control, kick, and so on)",
    "pause" -> "pause",
    "next" -> "give the level up"
  )

  val ActionNames: Vector[String] = Actions.map(_._1)

  /** Where the keys work: what the page says, and the actions that it is about. A match with
    * others has no pause and no level given up: one player cannot stop the others.
    */
  val Where: Vector[(String, Vector[String])] = Vector(
    "In a local game and in an online match" ->
      Vector("up", "left", "down", "right", "stop", "bomb", "special"),
    "In a local game and in a replay" -> Vector("pause"),
    "In a local game only" -> Vector("next")
  )

  val DefaultKeys: Map[String, Vector[String]] = Map(
    "up" -> Vector("arrowup", "w"),
    "left" -> Vector("arrowleft", "a"),
    "down" -> Vector("arrowdown", "s"),
    "right" -> Vector("arrowright", "d"),
    "stop" -> Vector("c", "e"),
    "bomb" -> Vector("space", "enter"),
    "special" -> Vector("shift", "x"),
    "pause" -> Vector("p"),
    "next" -> Vector("n")
  )

  /** The name of a key, from the `key` of a keyboard event: in lower case, and "space" for the
    * space bar. A letter is the same key with and without shift.
    */
  def key(eventKey: String): String =
    if eventKey == " " then "space" else eventKey.toLowerCase

  /** How the page shows a key. */
  def label(key: String): String = key match
    case "arrowup"          => "\u2191"
    case "arrowdown"        => "\u2193"
    case "arrowleft"        => "\u2190"
    case "arrowright"       => "\u2192"
    case k if k.length == 1 => k.toUpperCase
    case k                  => k.take(1).toUpperCase + k.drop(1)

  /** Reads what `write` wrote. A text from somewhere else is not trusted: every value that is
    * missing or wrong becomes the default.
    */
  def read(text: String): Settings =
    val values = text.linesIterator.flatMap { line =>
      val at = line.indexOf('=')
      if at <= 0 then None else Some(line.take(at).trim -> line.drop(at + 1))
    }.toMap
    def number(name: String): Int = values.get(name).flatMap(_.trim.toIntOption).getOrElse(0)
    val keys = ActionNames.flatMap { action =>
      values.get(s"key.$action").map(v => action -> v.split(' ').toVector.filter(_.nonEmpty))
    }.toMap
    Settings(
      values.getOrElse("name", ""),
      values.getOrElse("shape", "").trim,
      number("bots"),
      number("lives"),
      number("wins"),
      keys,
      values.get("walk").exists(_.trim == "key")
    ).clean
