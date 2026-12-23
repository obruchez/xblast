package org.bruchez.olivier.xblast.media

import org.bruchez.olivier.xblast.sim.XbColor

/** How the original gives their colours to the pictures (color.c). */
object Colouring:

  /** CchToPpm: the red of the picture becomes the colour `bg`, its green adds the colour `add`, its
    * blue is a highlight, and what is left is the colour `fg`. For the blocks of a level and the
    * tiles of the status bar. Gives a new picture.
    */
  def cch(image: Rgb, fg: Int, bg: Int, add: Int): Rgb =
    val fgRgb = Array(XbColor.red(fg), XbColor.green(fg), XbColor.blue(fg))
    val bgRgb = Array(XbColor.red(bg), XbColor.green(bg), XbColor.blue(bg))
    val addRgb = Array(XbColor.red(add), XbColor.green(add), XbColor.blue(add))
    val in = image.data
    val out = new Array[Byte](in.length)
    var p = 0
    while p < in.length do
      // blue is highlight only; the bytes wrap like in the original
      val blue = in(p + 2) & 0xff
      val p0 = ((in(p) & 0xff) - blue) & 0xff
      val p1 = ((in(p + 1) & 0xff) - blue) & 0xff
      var c = 0
      while c < 3 do
        // never below zero: p0 is 255 at most
        val v = 31 * blue + fgRgb(c) * 255 + bgRgb(c) * p0 - fgRgb(c) * p0 + addRgb(c) * p1
        out(p + c) = (math.min(v, 8191) >> 5).toByte
        c += 1
      p += 3
    new Rgb(image.width, image.height, out)

  /** EpmToPpm: each layer of the picture gets one colour. For the players: helmet, face, body,
    * hands and feet, arms and legs, backpack, white.
    */
  def epm(layers: Layers, colors: IndexedSeq[Int]): Rgb =
    val pixels = layers.width * layers.height
    val n = layers.depth
    val red = Array.tabulate(n)(i => XbColor.red(colors(i)))
    val green = Array.tabulate(n)(i => XbColor.green(colors(i)))
    val blue = Array.tabulate(n)(i => XbColor.blue(colors(i)))
    val out = new Array[Byte](3 * pixels)
    var p = 0
    while p < pixels do
      var r = 0
      var g = 0
      var b = 0
      var i = 0
      while i < n do
        val v = layers.data(i * pixels + p) & 0xff
        r += v * red(i)
        g += v * green(i)
        b += v * blue(i)
        i += 1
      out(3 * p) = (math.min(r, 8191) >> 5).toByte
      out(3 * p + 1) = (math.min(g, 8191) >> 5).toByte
      out(3 * p + 2) = (math.min(b, 8191) >> 5).toByte
      p += 1
    new Rgb(layers.width, layers.height, out)
