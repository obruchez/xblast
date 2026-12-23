package org.bruchez.olivier.xblast.client

import org.scalajs.dom

/** The keyboard of the local player, as the action byte of a frame (see `Game.step`).
  *
  * In the original, a player walks until the stop key: here, releasing the key stops the player, as
  * players expect today. The game itself only sees the same bytes as always.
  */
final class Keys(target: dom.EventTarget):
  import Keys.*

  // the direction keys that are down, the last one pressed at the end
  private var held = Vector.empty[Int]
  // the directions to send, one per frame: a key pressed and released within one frame
  // still makes one step
  private var directions = Vector.empty[Int]
  private var bomb = false
  private var special = false

  /** called for the other keys, with `KeyboardEvent.key` in lower case */
  var onKey: String => Unit = _ => ()

  /** called at the first key, whatever it is */
  var onFirstKey: () => Unit = () => ()
  private var first = true

  private def dirOf(key: String): Int = key match
    case "arrowup" | "w"    => Up
    case "arrowleft" | "a"  => Left
    case "arrowdown" | "s"  => Down
    case "arrowright" | "d" => Right
    case _                  => 0

  target.addEventListener(
    "keydown",
    (e: dom.KeyboardEvent) =>
      if first then
        first = false
        onFirstKey()
      val key = e.key.toLowerCase
      val dir = dirOf(key)
      if dir != 0 then
        e.preventDefault()
        if !e.repeat then
          held = held.filter(_ != dir) :+ dir
          send(dir)
      else if key == " " || key == "enter" then
        e.preventDefault()
        if !e.repeat then bomb = true
      else if key == "shift" || key == "x" then
        e.preventDefault()
        if !e.repeat then special = true
      else if !e.repeat && !e.ctrlKey && !e.metaKey && !e.altKey then onKey(key)
  )

  target.addEventListener(
    "keyup",
    (e: dom.KeyboardEvent) =>
      val dir = dirOf(e.key.toLowerCase)
      if dir != 0 then
        val wasLast = held.lastOption.contains(dir)
        held = held.filter(_ != dir)
        // back to the key that is still down, or stop
        if wasLast then send(held.lastOption.getOrElse(Stop))
  )

  target.addEventListener(
    "blur",
    (_: dom.Event) =>
      if held.nonEmpty then send(Stop)
      held = Vector.empty
  )

  private def send(dir: Int): Unit =
    // never more than a few frames late: the oldest ones go
    directions = (directions :+ dir).takeRight(3)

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
