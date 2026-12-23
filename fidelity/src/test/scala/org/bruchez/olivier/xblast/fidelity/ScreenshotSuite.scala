package org.bruchez.olivier.xblast.fidelity

import java.awt.{Color, Font, RenderingHints, TexturePaint}
import java.awt.geom.Rectangle2D
import java.awt.image.BufferedImage
import java.nio.file.{Files, Path, Paths}
import javax.imageio.ImageIO

import org.bruchez.olivier.xblast.media.{Frame, Painter, Pixels, PlayerLook}
import org.bruchez.olivier.xblast.sim.{Game, GameSetup}

/** The picture of the game after some frames of reference games, drawn by the painter from the
  * original image files. The pictures go to `target/screenshots` as PNG files, to look at them.
  *
  * The original gives no pictures to compare with (the oracle has no display): the hashes here only
  * say that the pictures did not change since someone looked at them.
  */
class ScreenshotSuite extends munit.FunSuite:

  private val outDir = Paths.get("target", "screenshots")

  private def file(path: String): Option[Array[Byte]] =
    val p = Paths.get("assets", "image").resolve(path)
    if Files.isRegularFile(p) then Some(Files.readAllBytes(p)) else None

  /** Plays the first frames of a reference game, and draws the picture after frame `at`. */
  private def shot(traceName: String, at: Int): Frame =
    val trace = Trace.read(Levels.goldenDir.resolve(traceName + ".trace.gz"))
    val level = Levels.load(trace.level)
    val setup = GameSetup(trace.teams, trace.lives, useRecLives = trace.useRecLives)
    val game = new Game(level, setup, trace.seed)
    val painter = new Painter(file)
    painter.level(level.blocks)
    painter.players(
      Vector.tabulate(trace.teams.length)(i => PlayerLook.defaults(i).inTeam(trace.teams(i)))
    )
    trace.frames.take(at).foreach(frame => game.step(frame.actions.toIndexedSeq.map(_ & 0xff)))
    val frame = new Frame(Painter.Width, Painter.Height)
    painter.paint(game.display, frame)
    Files.createDirectories(outDir)
    write(outDir.resolve(s"$traceName-$at.png"), frame, painter, game)
    frame

  /** The picture as a PNG file, with the letters that the painter leaves to a font. */
  private def write(path: Path, frame: Frame, painter: Painter, game: Game): Unit =
    val image = new BufferedImage(frame.width, Painter.UsedHeight, BufferedImage.TYPE_INT_RGB)
    for y <- 0 until Painter.UsedHeight; x <- 0 until frame.width do
      val v = frame.data(y * frame.width + x)
      image.setRGB(x, y, ((v & 0xff) << 16) | (v & 0xff00) | ((v >> 16) & 0xff))
    val g = image.createGraphics()
    g.setRenderingHint(RenderingHints.KEY_TEXT_ANTIALIASING, RenderingHints.VALUE_TEXT_ANTIALIAS_ON)
    val texture = painter.textTexture
    for line <- painter.texts(game.display) do
      if texture != null then
        val tile = new BufferedImage(texture.width, texture.height, BufferedImage.TYPE_INT_RGB)
        for y <- 0 until texture.height; x <- 0 until texture.width do
          val v = texture.data(y * texture.width + x)
          tile.setRGB(x, y, ((v & 0xff) << 16) | (v & 0xff00) | ((v >> 16) & 0xff))
        val origin = Painter.textOrigin(line.y, line.h)
        g.setPaint(
          new TexturePaint(tile, new Rectangle2D.Double(0, origin, tile.getWidth, tile.getHeight))
        )
      else g.setColor(Color.YELLOW)
      g.setFont(new Font(Font.SANS_SERIF, Font.BOLD, line.size))
      val metrics = g.getFontMetrics
      val clip = g.getClip
      g.clipRect(line.x, line.y, line.w, line.h)
      val x = line.x + (line.w - metrics.stringWidth(line.text)) / 2
      val y = line.y + (metrics.getAscent - metrics.getDescent + line.h) / 2
      g.drawString(line.text, x, y)
      g.setClip(clip)
    g.dispose()
    ImageIO.write(image, "png", path.toFile)

  // name of the trace, frame, hash of the picture (without the letters)
  private val shots = Vector(
    ("aqua.r4", 40, "2bc78c68e7524891"),
    ("aqua.r4", 150, "93f64684159a625b"),
    ("TheAllSeeingBombs.w3", 1400, "c8425e427c4fb5bf"),
    ("Dexpot17.r4", 200, "09dcdb0a73650c98")
  )

  test("pictures of reference games: the same as when someone looked at them") {
    for (name, at, expected) <- shots do
      assertEquals(f"${shot(name, at).hash}%016x", expected, s"$name frame $at")
  }

  test("a sprite that blinks is white, and a picture keeps the pixels outside its mask") {
    val frame = new Frame(4, 2)
    val pic = new Pixels(2, 1, Array(Pixels.White, 0))
    frame.fill(pic, 0, 0, 4, 2, 1, 0)
    assertEquals(
      frame.data.toVector,
      Vector(Pixels.Black, Pixels.White, Pixels.Black, Pixels.White).flatMap(v => Vector(v)) ++
        Vector(Pixels.Black, Pixels.White, Pixels.Black, Pixels.White)
    )
  }
