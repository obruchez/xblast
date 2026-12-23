package org.bruchez.olivier.xblast.fidelity

/** Names the parts of a scene of the oracle (see "The scene" in oracle/README.md). */
object Scene:

  private val MapSize = 15 * 13
  private val StatusSize = 20 * 2
  private val Leds = 60

  /** What the value number `index` of a scene is, in words. */
  def partAt(values: Array[Int], index: Int): String =
    if index < MapSize then s"map x=${index % 15} y=${index / 15}"
    else if index < MapSize + StatusSize then
      val i = index - MapSize
      s"status tile x=${i % 20} y=${i / 20}"
    else if index < MapSize + StatusSize + Leds then s"led ${index - MapSize - StatusSize}"
    else
      var pos = MapSize + StatusSize + Leds
      val boxes = values(pos)
      if index == pos then return "number of text boxes"
      pos += 1
      var b = 0
      while b < boxes do
        val length = values(pos + 5)
        val end = pos + 6 + length
        if index < end then
          val text = values.slice(pos + 6, end).map(_.toChar).mkString
          return s"text box $b, field ${index - pos}, text '$text'"
        pos = end
        b += 1
      val sprites = values(pos)
      if index == pos then return "number of sprites"
      pos += 1
      val fields = Vector("type", "mode", "x", "y", "ysort", "anime", "index")
      var s = 0
      while s < sprites do
        val size = if values(pos) == 1 || values(pos) == 2 then 7 else 6
        if index < pos + size then
          val kind = if values(pos) == 1 then "player" else "bomb"
          return s"sprite $s ($kind ${values(pos + 6)}), ${fields(index - pos)}"
        pos += size
        s += 1
      if index == pos then "number of sounds"
      else
        val i = index - pos - 1
        s"sound ${i / 3}, ${Vector("play", "id", "position")(i % 3)}"
