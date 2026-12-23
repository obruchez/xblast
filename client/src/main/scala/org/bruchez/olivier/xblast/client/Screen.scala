package org.bruchez.olivier.xblast.client

import scala.scalajs.js
import scala.scalajs.js.typedarray.Int32Array

import org.scalajs.dom

import org.bruchez.olivier.xblast.media.{Frame, Painter, Pixels, TextLine}

/** Shows the picture of the painter in a canvas, and draws the letters, which the painter leaves
  * out: the original used bold Helvetica, with a texture.
  */
final class Screen(canvas: dom.html.Canvas, texture: Pixels | Null):

  private val ctx =
    canvas.getContext("2d").asInstanceOf[dom.CanvasRenderingContext2D]
  private val image = ctx.createImageData(Painter.Width, Painter.Height)
  // the pixels of the image, one number per pixel: the same layout as `Frame.data`
  private val pixels = new Int32Array(
    image.data.asInstanceOf[js.Dynamic].buffer.asInstanceOf[js.typedarray.ArrayBuffer]
  )

  private def canvasOf(pic: Pixels): dom.html.Canvas =
    val c = dom.document.createElement("canvas").asInstanceOf[dom.html.Canvas]
    c.width = pic.width
    c.height = pic.height
    val g = c.getContext("2d").asInstanceOf[dom.CanvasRenderingContext2D]
    val data = g.createImageData(pic.width, pic.height)
    val view = new Int32Array(
      data.data.asInstanceOf[js.Dynamic].buffer.asInstanceOf[js.typedarray.ArrayBuffer]
    )
    var i = 0
    while i < pic.data.length do
      view(i) = pic.data(i)
      i += 1
    g.putImageData(data, 0, 0)
    c

  private val pattern: js.Any =
    if texture == null then "#ffd700"
    else ctx.createPattern(canvasOf(texture), "repeat").asInstanceOf[js.Any]

  /** Small words over the picture, for the level editor.
    *
    * @param marks
    *   where the word starts, and the word
    */
  def labels(marks: Seq[(Int, Int, String)]): Unit =
    ctx.textAlign = "left"
    ctx.textBaseline = "top"
    ctx.font = "bold 14px Helvetica, Arial, sans-serif"
    for (x, y, word) <- marks do
      ctx.fillStyle = "rgba(0, 0, 0, 0.75)"
      ctx.fillRect(x, y, ctx.measureText(word).width + 8, 19)
      ctx.fillStyle = "#ffd700"
      ctx.fillText(word, x + 4, y + 3)

  /** @param banner
    *   lines of text over the middle of the map, the first one bigger; or none
    * @param columns
    *   under the banner: columns of lines, each with its title
    */
  def show(
      frame: Frame,
      texts: Seq[TextLine],
      banner: Seq[String],
      columns: Seq[(String, Seq[String])] = Nil
  ): Unit =
    var i = 0
    val data = frame.data
    while i < data.length do
      pixels(i) = data(i)
      i += 1
    ctx.putImageData(image, 0, 0)
    ctx.textAlign = "center"
    ctx.textBaseline = "middle"
    for line <- texts do
      ctx.save()
      ctx.beginPath()
      ctx.rect(line.x, line.y, line.w, line.h)
      ctx.clip()
      // the texture starts at the left edge of the window and at this height
      val origin = Painter.textOrigin(line.y, line.h)
      ctx.translate(0, origin)
      ctx.asInstanceOf[js.Dynamic].fillStyle = pattern
      ctx.font = s"bold ${line.size}px Helvetica, Arial, sans-serif"
      ctx.fillText(line.text, line.x + line.w / 2.0, line.y + line.h / 2.0 + 1 - origin)
      ctx.restore()
    if banner.nonEmpty then
      val head = 64 + 34 * (banner.length - 1)
      val rows = columns.map(_._2.length).maxOption.getOrElse(0)
      val body = if columns.isEmpty then 0 else 52 + 24 * rows
      val top = (Painter.PixH - head - body) / 2
      ctx.fillStyle = "rgba(0, 0, 0, 0.7)"
      ctx.fillRect(0, top, Painter.Width, head + body)
      ctx.fillStyle = "#ffd700"
      for (line, i) <- banner.zipWithIndex do
        ctx.font = s"bold ${if i == 0 then 36 else 20}px Helvetica, Arial, sans-serif"
        ctx.fillText(line, Painter.Width / 2.0, top + (if i == 0 then 32 else 40 + 34 * i), 920)
      val width = Painter.Width / math.max(columns.length, 1)
      for ((title, lines), column) <- columns.zipWithIndex do
        val x = width * column + width / 2.0
        val y = top + head + 22
        ctx.fillStyle = "#ffd700"
        ctx.font = "bold 18px Helvetica, Arial, sans-serif"
        ctx.fillText(title, x, y, width - 24)
        ctx.fillStyle = "#f0ecdc"
        ctx.font = "16px Helvetica, Arial, sans-serif"
        for (line, i) <- lines.zipWithIndex do ctx.fillText(line, x, y + 30 + 24 * i, width - 24)
