package org.bruchez.olivier.xblast.client

import scala.concurrent.Future
import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue
import scala.scalajs.js.Thenable.Implicits.*
import scala.scalajs.js.typedarray.{Int8Array, int8Array2ByteArray}
import scala.util.{Failure, Success}

import org.scalajs.dom

import org.bruchez.olivier.xblast.media.Pack

object Main:

  private def pack(url: String): Future[Pack] =
    for
      response <- dom.fetch(url)
      _ = if !response.ok then throw new RuntimeException(s"$url: ${response.status}")
      buffer <- response.arrayBuffer()
    yield Pack
      .read(int8Array2ByteArray(new Int8Array(buffer)))
      .getOrElse(throw new RuntimeException(s"$url: not a pack"))

  def main(args: Array[String]): Unit =
    val status = dom.document.getElementById("status")
    val canvas = dom.document.getElementById("screen").asInstanceOf[dom.html.Canvas]
    val loaded =
      for
        images <- pack("images.pack")
        levels <- pack("levels.pack")
        sounds <- pack("sounds.pack")
      yield new LocalGame(images, levels, sounds, canvas, status)
    loaded.onComplete {
      case Success(game)    => game.start()
      case Failure(problem) =>
        status.textContent = s"Cannot start: ${problem.getMessage}"
        dom.console.error(problem.toString)
    }
