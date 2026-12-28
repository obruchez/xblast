package org.bruchez.olivier.xblast.client

import org.scalajs.dom

/** The keyboard of the local player, as the action byte of a frame (see `Game.step`).
  *
  * In the original, a player walks until the stop key: here, releasing the key stops the player, as
  * players expect today, unless `walkOn` is set. The game itself only sees the same bytes as
  * always.
  */
final class Keys(target: dom.EventTarget):
  import Keys.*

  /** as in the original: releasing a walk key does not stop the player (see `Settings.walkOn`) */
  var walkOn = false

  /** the action of each key (see `Settings.bindings`) */
  var bindings: Map[String, String] = Settings().bindings

  // the direction keys that are down, the last one pressed at the end
  private var held = Vector.empty[Int]
  // the directions to send, one per frame: a key pressed and released within one frame
  // still makes one step
  private var directions = Vector.empty[Int]
  private var bomb = false
  private var special = false

  /** called for the actions that are not for the player in the game: "pause", "next" */
  var onCommand: String => Unit = _ => ()

  /** called when the bomb key goes down, also when no game reads the keys: after a match, the
    * key starts the next one
    */
  var onBomb: () => Unit = () => ()

  /** When set, the next key goes there and nowhere else: to choose the key of an action. */
  var capture: Option[String => Unit] = None

  /** The keys of an action as the page shows them, for a message: "Enter or Space". */
  def labels(action: String): String =
    val mine = bindings.toVector.collect { case (key, `action`) => key }.sorted.map(Settings.label)
    if mine.isEmpty then s"The key for \"$action\" (none is set)" else mine.mkString(" or ")

  private def dirOf(key: String): Int = bindings.getOrElse(key, "") match
    case "up"    => Up
    case "left"  => Left
    case "down"  => Down
    case "right" => Right
    case _       => 0

  /** True when the key is for a field of the page, not for the game. */
  private def typing(e: dom.KeyboardEvent): Boolean = e.target match
    case _: dom.html.Input | _: dom.html.Select | _: dom.html.TextArea => true
    case _                                                             => false

  target.addEventListener(
    "keydown",
    (e: dom.KeyboardEvent) =>
      val key = Settings.key(e.key)
      capture match
        case Some(chosen) =>
          e.preventDefault()
          if !e.repeat then
            capture = None
            chosen(key)
        case None =>
          if !typing(e) && !e.ctrlKey && !e.metaKey && !e.altKey then
            bindings.get(key).foreach { action =>
              e.preventDefault()
              if !e.repeat then
                val dir = dirOf(key)
                if dir != 0 then
                  held = held.filter(_ != dir) :+ dir
                  send(dir)
                else if action == "stop" then send(Stop)
                else if action == "bomb" then
                  bomb = true
                  onBomb()
                else if action == "special" then special = true
                else onCommand(action)
            }
  )

  target.addEventListener(
    "keyup",
    (e: dom.KeyboardEvent) =>
      val dir = dirOf(Settings.key(e.key))
      if dir != 0 then
        val wasLast = held.lastOption.contains(dir)
        held = held.filter(_ != dir)
        // back to the key that is still down, or stop
        if wasLast && !walkOn then send(held.lastOption.getOrElse(Stop))
  )

  target.addEventListener(
    "blur",
    (_: dom.Event) =>
      if held.nonEmpty && !walkOn then send(Stop)
      held = Vector.empty
  )

  private def send(dir: Int): Unit =
    // never more than a few frames late: the oldest ones go
    directions = (directions :+ dir).takeRight(3)

  /** Forgets what was pressed: for a new game. */
  def reset(): Unit =
    held = Vector.empty
    directions = Vector.empty
    bomb = false
    special = false

  /** The byte of this frame; what was pressed is sent once. */
  def action(): Int =
    val direction = directions.headOption.getOrElse(0)
    directions = directions.drop(1)
    val value = direction | (if bomb then BombBit else 0) | (if special then SpecialBit else 0)
    bomb = false
    special = false
    value

object Keys:
  // PlayerActionToByte of the original
  val Stop = 1
  val Up = 2
  val Left = 3
  val Down = 4
  val Right = 5
  val BombBit = 0x08
  val SpecialBit = 0x10
