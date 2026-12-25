package org.bruchez.olivier.xblast.client

import scala.collection.mutable
import scala.scalajs.js

import org.scalajs.dom

import org.bruchez.olivier.xblast.media.{Pack, SoundFiles}
import org.bruchez.olivier.xblast.sim.{Display, SoundEvent}

/** Plays the sounds of the original with Web Audio, like its sound server does: a mono sound goes
  * left or right with its position, a stereo sound plays as it is.
  */
final class Audio(sounds: Pack):

  private var context: dom.AudioContext | Null = null
  private val buffers = mutable.Map.empty[Int, Option[dom.AudioBuffer]]
  private val playing = mutable.Map.empty[Int, Vector[dom.AudioBufferSourceNode]]

  /** how many sounds were started, for tests in the browser */
  var started = 0

  /** The switch of the page: nothing is played when it is off. */
  private var wanted = false
  def on: Boolean = wanted
  def on_=(value: Boolean): Unit =
    wanted = value
    if !value then stopAll()

  /** "running" when the browser lets the page make sound */
  def state: String = if context == null then "none" else context.nn.state

  /** A browser only lets a page make sound after a key or a click: to call then. */
  def unlock(): Unit =
    if context == null then context = new dom.AudioContext()
    context.nn.resume()

  private def buffer(ctx: dom.AudioContext, sound: Int): Option[dom.AudioBuffer] =
    buffers.getOrElseUpdate(
      sound,
      for
        file <- SoundFiles.table.lift(sound)
        raw <- sounds.file(file.name + ".raw")
        channels = if file.mono then 1 else 2
        frames = raw.length / channels
        if frames > 0
      yield
        val out = ctx.createBuffer(channels, frames, SoundFiles.SampleRate)
        for c <- 0 until channels do
          val data = out.getChannelData(c)
          var i = 0
          while i < frames do
            // 8 bits, 128 is silence
            data(i) = (((raw(i * channels + c) & 0xff) - 128) / 128.0).toFloat
            i += 1
        out
    )

  /** The sounds that the game asked during one frame. */
  def play(events: collection.Seq[SoundEvent]): Unit =
    val ctx = context
    if wanted && ctx != null && ctx.state == "running" then
      for event <- events do
        if !event.play then
          if event.sound == Display.StopAllSounds then stopAll() else stop(event.sound)
        else
          for
            file <- SoundFiles.table.lift(event.sound)
            data <- buffer(ctx, event.sound)
          do
            val source = ctx.createBufferSource()
            source.buffer = data
            source.loop = file.repeat
            if file.mono then
              val (left, right) = SoundFiles.gains(event.position)
              val merger = ctx.createChannelMerger(2)
              for (gain, channel) <- Seq(left -> 0, right -> 1) do
                val node = ctx.createGain()
                node.gain.value = gain
                source.connect(node)
                // to one input of the merger: left or right
                node.asInstanceOf[js.Dynamic].connect(merger, 0, channel)
              merger.connect(ctx.destination)
            else source.connect(ctx.destination)
            playing(event.sound) = playing.getOrElse(event.sound, Vector.empty) :+ source
            source.onended = (_: dom.Event) =>
              playing(event.sound) =
                playing.getOrElse(event.sound, Vector.empty).filter(_ ne source)
            source.start()
            started += 1

  private def stop(sound: Int): Unit =
    for source <- playing.getOrElse(sound, Vector.empty) do
      try source.stop()
      catch case _: js.JavaScriptException => ()
    playing.remove(sound)

  /** Stops everything: between two levels. */
  def stopAll(): Unit = playing.keys.toVector.foreach(stop)
