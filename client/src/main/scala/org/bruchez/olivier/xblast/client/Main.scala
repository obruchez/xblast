package org.bruchez.olivier.xblast.client

import scala.concurrent.Future
import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue
import scala.scalajs.js
import scala.scalajs.js.Thenable.Implicits.*
import scala.scalajs.js.typedarray.{Int8Array, int8Array2ByteArray}
import scala.util.{Failure, Success}

import org.scalajs.dom

import org.bruchez.olivier.xblast.media.{Pack, Painter}
import org.bruchez.olivier.xblast.sim.LevelConfig

object Main:

  /** where the browser keeps the choice of the sound: "on" or "off" */
  val SoundKey = "xblast.sound"

  private def pack(url: String): Future[Pack] =
    for
      response <- dom.fetch(url)
      _ = if !response.ok then throw new RuntimeException(s"$url: ${response.status}")
      buffer <- response.arrayBuffer()
    yield Pack
      .read(int8Array2ByteArray(new Int8Array(buffer)))
      .getOrElse(throw new RuntimeException(s"$url: not a pack"))

  /** The page is ready: the settings, then a first game with them. */
  private def run(images: Pack, levels: Pack, sounds: Pack): Unit =
    val status = dom.document.getElementById("status")
    val canvas = dom.document.getElementById("screen").asInstanceOf[dom.html.Canvas]
    val painter = new Painter(images.file)
    val audio = new Audio(sounds)
    val keys = new Keys(dom.window)
    // The keyboard goes to the game, and the page stays where it is: the visitor can be far down.
    def toGame(): Unit = canvas.focus(new dom.FocusOptions { preventScroll = true })
    // Something new takes the screen: the keyboard goes to the game, and the page goes to the top,
    // where the game is.
    def showGame(): Unit =
      toGame()
      dom.window.scrollTo(0, 0)
    // The sound is off until the player turns it on; the browser keeps the choice.
    val switch = dom.document.getElementById("sound").asInstanceOf[dom.html.Button]
    def showSound(): Unit =
      switch.textContent = if audio.on then "Sound: on" else "Sound: off"
      switch.classList.toggle("on", audio.on)
    audio.on =
      try dom.window.localStorage.getItem(SoundKey) == "on"
      catch case _: js.JavaScriptException => false
    showSound()
    switch.addEventListener(
      "click",
      (_: dom.Event) =>
        audio.on = !audio.on
        // a click: the browser lets the sound start now
        if audio.on then audio.unlock()
        try dom.window.localStorage.setItem(SoundKey, if audio.on then "on" else "off")
        catch case _: js.JavaScriptException => ()
        showSound()
        toGame()
    )
    // A browser lets a page make sound only after a key or a click, and not after every key (not
    // after Escape, not after Shift alone): so the page asks again until the sound runs.
    for kind <- Seq("keydown", "pointerdown") do
      dom.window.addEventListener(
        kind,
        (_: dom.Event) => if audio.on && audio.state != "running" then audio.unlock(),
        true
      )
    val stage =
      new Stage(levels, painter, new Screen(canvas, painter.textTexture), audio, keys, status)
    var game: Option[LocalGame] = None
    var online: Option[Online] = None
    var editor: Option[Editor] = None
    def stopLocal(): Unit =
      game.foreach(_.stop())
      game = None
    def play(settings: Settings, only: Option[LevelConfig]): Unit =
      stopLocal()
      online.foreach(_.toLocal())
      editor.foreach(_.leave())
      val next = new LocalGame(stage, settings, only)
      game = Some(next)
      next.start()
      showGame()
    val panel = new SettingsPanel(keys, play(_, None), () => toGame())
    online = Some(
      new Online(
        stage,
        () => panel.current.name,
        () =>
          stopLocal()
          editor.foreach(_.leave())
        ,
        () => toGame(),
        () => showGame()
      )
    )
    editor = Some(
      new Editor(
        stage,
        () =>
          stopLocal()
          online.foreach(_.toLocal())
        ,
        level => play(panel.current, Some(level))
      )
    )
    play(panel.current, None)

  def main(args: Array[String]): Unit =
    val loaded =
      for
        images <- pack("images.pack")
        levels <- pack("levels.pack")
        sounds <- pack("sounds.pack")
      yield (images, levels, sounds)
    loaded.onComplete {
      case Success((images, levels, sounds)) => run(images, levels, sounds)
      case Failure(problem)                  =>
        dom.document.getElementById("status").textContent = s"Cannot start: ${problem.getMessage}"
        dom.console.error(problem.toString)
    }
