package org.bruchez.olivier.xblast.media

import org.bruchez.olivier.xblast.sim.{BlockPicture, Display, Sprite, XbColor}

/** A picture ready to draw: one `Int` per pixel, its bytes in memory are red, green, blue and alpha
  * (so the lowest byte is red). Alpha is 255, or 0 for a pixel outside the mask.
  */
final class Pixels(val width: Int, val height: Int, val data: Array[Int])

object Pixels:

  private def pack(r: Int, g: Int, b: Int): Int = 0xff000000 | (b << 16) | (g << 8) | r

  val White: Int = pack(255, 255, 255)
  val Black: Int = pack(0, 0, 0)

  /** The picture, all of it, or only the pixels of the mask. */
  def apply(image: Rgb, mask: Bits | Null = null): Pixels =
    val out = new Array[Int](image.width * image.height)
    var p = 0
    var y = 0
    while y < image.height do
      var x = 0
      while x < image.width do
        if mask == null || (x < mask.width && y < mask.height && mask(x, y)) then
          out(p) = pack(
            image.data(3 * p) & 0xff,
            image.data(3 * p + 1) & 0xff,
            image.data(3 * p + 2) & 0xff
          )
        p += 1
        x += 1
      y += 1
    new Pixels(image.width, image.height, out)

  /** The shape of the mask, in white: a sprite that blinks. */
  def shape(mask: Bits): Pixels =
    val out = new Array[Int](mask.width * mask.height)
    var y = 0
    while y < mask.height do
      var x = 0
      while x < mask.width do
        if mask(x, y) then out(y * mask.width + x) = White
        x += 1
      y += 1
    new Pixels(mask.width, mask.height, out)

/** The picture of the game, as the window of the original shows it. */
final class Frame(val width: Int, val height: Int):

  val data: Array[Int] = Array.fill(width * height)(Pixels.Black)

  /** Fills a rectangle with a picture, repeated, its corner at (`originX`, `originY`): what X11
    * does with a tile. Pixels outside the mask of the picture are left as they are.
    */
  def fill(pic: Pixels, x: Int, y: Int, w: Int, h: Int, originX: Int, originY: Int): Unit =
    val x0 = math.max(x, 0)
    val x1 = math.min(x + w, width)
    var py = math.max(y, 0)
    val y1 = math.min(y + h, height)
    while py < y1 do
      val sy = Math.floorMod(py - originY, pic.height)
      var px = x0
      while px < x1 do
        val v = pic.data(sy * pic.width + Math.floorMod(px - originX, pic.width))
        if v != 0 then data(py * width + px) = v
        px += 1
      py += 1

  /** Draws a picture once, its corner at (`x`, `y`), cut to `w` by `h` pixels. */
  def draw(pic: Pixels, x: Int, y: Int, w: Int, h: Int): Unit =
    val x0 = math.max(x, 0)
    val x1 = math.min(x + math.min(w, pic.width), width)
    var py = math.max(y, 0)
    val y1 = math.min(y + math.min(h, pic.height), height)
    while py < y1 do
      var src = (py - y) * pic.width + (x0 - x)
      var dst = py * width + x0
      val end = py * width + x1
      while dst < end do
        val v = pic.data(src)
        if v != 0 then data(dst) = v
        src += 1
        dst += 1
      py += 1

  /** FNV-1a 64 of the pixels. */
  def hash: Long =
    var h = 0xcbf29ce484222325L
    var i = 0
    while i < data.length do
      h = (h ^ (data(i) & 0xffffffffL)) * 0x100000001b3L
      i += 1
    h

/** How a player looks: one of the 20 shapes, and seven colours (helmet, face, body, hands and feet,
  * arms and legs, backpack, white).
  */
final case class PlayerLook(shape: String, colors: Vector[Int]):

  /** RetrievePlayerGraphics: in a team game, body, hands and feet take the colour of the team. */
  def inTeam(team: Int): PlayerLook =
    if team < 1 || team > 3 then this
    else
      val color = PlayerLook.TeamColors(team - 1)
      copy(colors = colors.updated(2, color).updated(3, color))

object PlayerLook:
  import XbColor.*

  val TeamColors: Vector[Int] = Vector(Red, Green, Blue)

  /** The shapes of the original, the default one first: each has its files in `image/sprite`. */
  val Shapes: Vector[String] = Vector(
    "normal",
    "cowboy",
    "fat",
    "felix",
    "girl",
    "golem",
    "iceman",
    "insect",
    "jedi",
    "kenny",
    "mecha",
    "ping",
    "punk",
    "skull",
    "sticky",
    "tall",
    "tutorial",
    "wuschel",
    "wusel",
    "xmas"
  )

  /** The six default players of the original (cfg_player.c). */
  val defaults: Vector[PlayerLook] = Vector(
    PlayerLook("normal", Vector(Turquoise, LightSalmon, White, Gray75, Gray25, RoyalBlue, White)),
    PlayerLook("normal", Vector(MidnightBlue, LightSalmon, NavyBlue, Red, RoyalBlue, Gold, White)),
    PlayerLook(
      "normal",
      Vector(Red, LightSalmon, Red, ForestGreen, IndianRed, DarkSeaGreen, White)
    ),
    PlayerLook(
      "fat",
      Vector(Yellow, LightSalmon, SpringGreen, OrangeRed, LightYellow, RoyalBlue, White)
    ),
    PlayerLook(
      "girl",
      Vector(DeepPink, LightSalmon, Orchid, SpringGreen, RoyalBlue, DeepPink, White)
    ),
    PlayerLook("tall", Vector(Black, Tan, Black, Orange, Black, Orange, White))
  )

/** A box of text of the status bar, for the code that draws the letters: the painter draws the box,
  * not the letters (it has no font).
  */
final case class TextLine(x: Int, y: Int, w: Int, h: Int, size: Int, text: String)

/** Draws what the screen of the original shows, from the same pictures and with the same rules
  * (x11c_tile.c, x11c_sprite.c, x11c_text.c). No letters: see `texts`.
  *
  * @param files
  *   the bytes of a file of the original, by its path under `image/` ("block/wall.ppm")
  */
final class Painter(files: String => Option[Array[Byte]]):
  import Painter.*

  // the default colours of the original (x11_config.c)
  private val darkText1 = XbColor.Black
  private val darkText2 = XbColor.MidnightBlue
  private val lightText1 = XbColor.Gold
  private val lightText2 = XbColor.Yellow
  private val statusFg = XbColor.LightGoldenrod
  private val statusBg = XbColor.SaddleBrown
  private val statusLed = XbColor.SpringGreen

  private def ppm(path: String): Option[Rgb] = files(path + ".ppm").flatMap(Images.readPpm)
  private def pbm(path: String): Option[Bits] = files(path + ".pbm").flatMap(Images.readPbm)
  private def epm(path: String): Option[Layers] = files(path + ".epm").flatMap(Images.readEpm)

  private def cch(path: String, bg: Int, add: Int): Pixels | Null =
    ppm(path).map(image => Pixels(Colouring.cch(image, XbColor.Black, bg, add))).orNull

  private def masked(path: String): Pixels | Null =
    (for image <- ppm(path); mask <- pbm(path) yield Pixels(image, mask)).orNull

  private def shape(path: String): Pixels | Null = pbm(path).map(Pixels.shape).orNull

  // InitTiles: the lights of the clock (off, on, shrink, scramble) and the tiles of the bar
  private val leds: Array[Pixels | Null] = Array(
    cch("score/led_off", statusFg, statusLed),
    cch("score/led_on", statusFg, statusLed),
    cch("score/led_on", statusFg, XbColor.Red),
    cch("score/led_on", statusFg, XbColor.Orange),
    cch("score/led_on", statusFg, XbColor.Blue)
  )
  private val scoreTiles = new Array[Pixels | Null](Display.SbSickAbort + MaxPlayers)
  locally {
    val names = Vector("tile_void", "text_left", "text_middle", "text_right")
    for i <- names.indices do scoreTiles(i) = cch("score/" + names(i), statusFg, statusBg)
  }

  // InitSprites: bombs and flames, each with its mask, and the pictures that all players share
  private val bombs: Array[Array[Pixels | Null]] =
    Array("bomb", "mini").map(kind => BombFrames.map(f => masked(s"explosion/${kind}_$f")))
  private val bombShapes: Array[Array[Pixels | Null]] =
    Array("bomb", "mini").map(kind => BombFrames.map(f => shape(s"explosion/${kind}_$f")))
  private val flames: Array[Pixels | Null] =
    Array.tabulate(Explosions)(i => masked(f"explosion/expl$i%02x"))
  private val shared: Array[Pixels | Null] = SharedSprites.map(name => masked("sprite/" + name))
  private val sharedShapes: Array[Pixels | Null] =
    SharedSprites.map(name => shape("sprite/" + name))

  // x11c_text.c: the two textures of the text
  private val textBack: Pixels | Null = cch("misc/text_bg", darkText1, darkText2)
  private val textFront: Pixels | Null = cch("misc/text_fg", lightText1, lightText2)

  /** The texture of the letters (64 by 96 pixels), repeated from the left edge of the window and
    * from `textOrigin` of the box.
    */
  def textTexture: Pixels | Null = textFront

  private val blocks = new Array[Pixels | Null](MaxBlock)
  private val flameBlocks = new Array[Pixels | Null](Explosions)
  private var looks = Vector.empty[PlayerLook]
  // the pictures of the players, read when they are first needed
  private val playerSprites = Array.fill(MaxPlayers)(new Array[Pixels | Null](PlayerFiles.length))
  private val playerShapes = Array.fill(MaxPlayers)(new Array[Pixels | Null](PlayerFiles.length))
  private val playerLoaded = Array.fill(MaxPlayers)(new Array[Boolean](PlayerFiles.length))

  /** ConfigLevelGraphics: the blocks of a level, then GUI_InitExplosionBlocks: each flame on the
    * floor of the level.
    */
  def level(pictures: Vector[BlockPicture]): Unit =
    for i <- 0 until MaxBlock do
      val block = pictures(i)
      def load(name: String): Option[Pixels] = ppm("block/" + name).map { image =>
        Pixels(if block.coloured then Colouring.cch(image, block.fg, block.bg, block.add)
        else image)
      }
      blocks(i) = load(block.name).orElse(load("unknown-file")).orNull
    for i <- 0 until Explosions do
      val floor = blocks(0)
      if floor == null then flameBlocks(i) = null
      else
        val tile = new Frame(BlockWidth, BlockHeight)
        tile.fill(floor, 0, 0, BlockWidth, BlockHeight, 0, 0)
        val flame = flames(i)
        if flame != null then tile.fill(flame, 0, 0, BlockWidth, BlockHeight, 0, 0)
        flameBlocks(i) = new Pixels(BlockWidth, BlockHeight, tile.data)

  /** The players of the game: their pictures, and their faces in the status bar
    * (GUI_LoadPlayerScoreTiles).
    */
  def players(newLooks: Vector[PlayerLook]): Unit =
    looks = newLooks
    for p <- 0 until MaxPlayers do java.util.Arrays.fill(playerLoaded(p), false)
    for p <- looks.indices do
      val c = looks(p).colors
      val colors = Vector(c(0), c(1), c(3), c(4), statusFg, statusBg, XbColor.White)
      for (name, first) <- ScoreFaces do
        scoreTiles(first + p) =
          epm("score/" + name).map(layers => Pixels(Colouring.epm(layers, colors))).orNull

  private def loadPlayer(player: Int, anime: Int): Unit =
    if !playerLoaded(player)(anime) then
      playerLoaded(player)(anime) = true
      val look = looks(player)
      val path = "sprite/" + look.shape + PlayerFiles(anime)
      val mask = pbm(path)
      playerSprites(player)(anime) = (for layers <- epm(path); m <- mask
      yield Pixels(Colouring.epm(layers, look.colors), m)).orNull
      playerShapes(player)(anime) = mask.map(Pixels.shape).orNull

  /** Draws everything but the letters. */
  def paint(display: Display, frame: Frame): Unit =
    // the map: a block, or a flame on the floor
    var y = 0
    while y < MazeH do
      var x = 0
      while x < MazeW do
        val square = display.square(x, y)
        val pic =
          if square >= 256 then flameBlocks(square - 256)
          else if square >= 0 && square < MaxBlock then blocks(square)
          else null
        if pic != null then
          frame.draw(pic, x * BlockWidth, y * BlockHeight, BlockWidth, BlockHeight)
        x += 1
      y += 1
    // the status bar, then the lights of the clock (they cover the top of its second line)
    y = 0
    while y < Display.StatH do
      var x = 0
      while x < Display.StatW do
        val tile = display.scoreTile(x, y)
        val pic = if tile >= 0 && tile < scoreTiles.length then scoreTiles(tile) else null
        if pic != null then
          frame.draw(pic, x * StatWidth, PixH + y * StatHeight, StatWidth, StatHeight)
        x += 1
      y += 1
    var i = 0
    while i < Display.Leds do
      val led = display.timeLed(i)
      val pic = if led >= 0 && led < leds.length then leds(led) else null
      if pic != null then frame.draw(pic, i * LedWidth, PixH + StatHeight, LedWidth, LedHeight)
      i += 1
    // the boxes of the texts
    for box <- display.textBoxes do
      if (box.flags & FlagBoxed) != 0 then drawBox(frame, box.x, box.y, box.w, box.h)
    // the sprites, in the order of the list
    for sprite <- display.sprites do
      if sprite.shown then
        if sprite.kind == Sprite.Bomb then
          val pics = if sprite.masked then bombShapes else bombs
          val pic = pics(sprite.index)(sprite.anime)
          if pic != null then frame.draw(pic, sprite.x, sprite.y, BlockWidth, BlockHeight)
        else if sprite.kind == Sprite.Text then
          if (sprite.anime & FlagBoxed) != 0 then
            drawBox(frame, sprite.x, sprite.y, sprite.w, sprite.h)
        else if sprite.kind == Sprite.Player then
          val anime = sprite.anime
          val pic =
            if anime >= PlayerFiles.length then
              (if sprite.masked then sharedShapes else shared) (anime - PlayerFiles.length)
            else if sprite.index < looks.length then
              loadPlayer(sprite.index, anime)
              (if sprite.masked then playerShapes else playerSprites) (sprite.index)(anime)
            else null
          if pic != null then
            val r = SpriteRects(anime)
            frame.draw(pic, sprite.x + r(0), sprite.y + r(1), r(2), r(3))

  /** The box of a text: its background, and a frame in the colours of the letters. */
  private def drawBox(frame: Frame, x: Int, y: Int, w: Int, h: Int): Unit =
    if textBack != null && textFront != null then
      val origin = textOrigin(y, h)
      frame.fill(textBack, x, y, w, h, 0, origin)
      // XDrawRectangle with lines of 2 pixels
      frame.fill(textFront, x - 1, y - 1, w + 2, 2, 0, origin)
      frame.fill(textFront, x - 1, y + h - 1, w + 2, 2, 0, origin)
      frame.fill(textFront, x - 1, y - 1, 2, h + 2, 0, origin)
      frame.fill(textFront, x + w - 1, y - 1, 2, h + 2, 0, origin)

  /** The texts of the status bar, then those among the sprites: where, how big, and what. */
  def texts(display: Display): Vector[TextLine] =
    val bar = display.textBoxes.iterator
      .filter(_.text.nonEmpty)
      .map(box => TextLine(box.x, box.y, box.w, box.h, FontSizes(box.flags & 3), box.text))
    val others = display.sprites.iterator
      .filter(s => s.kind == Sprite.Text && s.shown && s.text.nonEmpty)
      .map(s => TextLine(s.x, s.y, s.w, s.h, FontSizes(s.anime & 3), s.text))
    (bar ++ others).toVector

object Painter:

  val MazeW = 15
  val MazeH = 13
  val BlockWidth = 64
  val BlockHeight = 48
  val StatWidth = 48
  val StatHeight = 48
  val LedWidth = 16
  val LedHeight = 16
  val PixW: Int = MazeW * BlockWidth
  val PixH: Int = MazeH * BlockHeight

  /** the window of the original: the map, two lines of status bar and the lights of the clock */
  val Width: Int = PixW
  val Height: Int = PixH + 2 * StatHeight + LedHeight

  /** what a local game uses of it: the second line of the status bar is for the chat */
  val UsedHeight: Int = PixH + StatHeight + LedHeight

  val MaxBlock = 11
  val MaxPlayers = 6
  val Explosions = 16

  private val FlagBoxed = 0x08

  /** the fonts of the original: bold Helvetica of 24, 18 and 14 pixels */
  val FontSizes: Vector[Int] = Vector(24, 18, 14, 14)

  /** Where the texture of a text starts, from the top of the window (XSetTSOrigin). */
  def textOrigin(y: Int, h: Int): Int = y + (h - BlockHeight) / 2

  private val BombFrames: Array[String] = (0 to 15).map(_.toString).toArray :+ "x"

  /** imgFileSpriteEpm: the file of each picture of a player, after the name of the shape */
  private val PlayerFiles: Array[String] =
    Array("D", "U", "R", "L").flatMap(d => Array("S", "0", "1", "2", "3").map(s => s"_${d}_$s")) ++
      Array("_DD", "_DL", "_DU", "_DR", "_L", "_L1", "_L2", "_W", "_W2", "_W3", "_B")

  /** imgFileSpritePpm: skeletons, the eyes of a player who is a bomb, the zombie */
  private val SharedSprites: Array[String] =
    Array("skel_D", "skel_L", "skel_U", "skel_R", "morph", "zombie")

  /** imgFileScorePlayer, with the first tile of each kind */
  private val ScoreFaces: Vector[(String, Int)] = Vector(
    "player_dead" -> Display.SbDead,
    "player_sick" -> Display.SbSick,
    "player" -> Display.SbPlayer,
    "player_abort" -> Display.SbAbort,
    "player_sick_abort" -> Display.SbSickAbort
  )

  /** imgRectSprite: where a picture of a player goes, from the position of its sprite (x, y), and
    * its size
    */
  private val SpriteRects: Array[Array[Int]] =
    def r(x: Int, y: Int, w: Int, h: Int) = Array(x * 8, y * 6, w * 8, h * 6)
    Array.fill(5)(r(0, 3, 8, 13)) ++ Array.fill(5)(r(0, 4, 8, 11)) ++
      Array.fill(5)(r(0, 4, 8, 11)) ++ Array.fill(5)(r(0, 4, 8, 12)) ++
      Array(r(0, 3, 8, 12), r(1, 6, 8, 10), r(0, 8, 8, 8), r(-1, 6, 8, 10)) ++
      Array.fill(3)(r(0, 4, 8, 11)) ++
      Array(r(0, 2, 8, 13), r(0, 2, 8, 13), r(0, 3, 8, 12), r(-4, -3, 16, 25)) ++
      Array(r(0, 5, 8, 10), r(0, 5, 8, 11), r(0, 5, 8, 9), r(0, 5, 8, 11)) ++
      Array(r(0, 7, 8, 8), r(0, 5, 8, 10))
