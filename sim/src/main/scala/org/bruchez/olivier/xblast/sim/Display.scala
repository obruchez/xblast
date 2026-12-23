// From sprite.c, status.c and map.c of XBlast TNT 2.10.4, (C) by Oliver Vogel and the XBlast TNT
// team. GPL-2.0-or-later.
package org.bruchez.olivier.xblast.sim

import scala.collection.mutable

import Geom.*

/** One thing that moves on the screen: a player or a bomb. */
final class Sprite private[sim] (
    /** `Sprite.Player`, `Sprite.Bomb` or `Sprite.Text` */
    val kind: Int,
    /** added to y to sort the sprites: the sprite with the larger sum is drawn on top */
    val ysort: Int,
    /** for a player: whose shape and colours the sprite shows (the "swapcolor" extra changes it,
      * until the end of the game); for a bomb: `Sprite.BombNormal` or `Sprite.BombMini`
      */
    var index: Int
):
  var x = 0
  var y = 0

  /** the picture: a value of `Anime` for a player, 0 to 16 for a bomb; for a text, its style (the
    * flags of the original)
    */
  var anime = 0

  /** for a text: the text and the size of its box */
  var text = ""
  var w = 0
  var h = 0

  /** `Sprite.Unmapped`, `Sprite.Mapped`, or `Sprite.Mapped | Sprite.Masked` */
  var mode = 0

  /** True when the sprite is on the screen. */
  def shown: Boolean = (mode & Sprite.Mapped) != 0

  /** True when the sprite blinks: the original then draws it as a mask. */
  def masked: Boolean = (mode & Sprite.Masked) != 0

object Sprite:
  val Player = 1
  val Bomb = 2
  val Text = 3

  val BombNormal = 0
  val BombMini = 1

  val Unmapped = 0
  val Mapped = 1 << 1
  val Masked = 1 << 2

/** The pictures of a player (BMSpriteAnimation). */
object Anime:
  val StopDown = 0
  val WalkDown0 = 1
  val StopUp = 5
  val WalkUp0 = 6
  val StopRight = 10
  val WalkRight0 = 11
  val StopLeft = 15
  val WalkLeft0 = 16
  val DamagedDown = 20
  val DamagedLeft = 21
  val DamagedUp = 22
  val DamagedRight = 23
  val Looser = 24
  val Looser1 = 25
  val Looser2 = 26
  val Winner = 27
  val Winner2 = 28
  val Winner3 = 29
  val BigWinner = 30
  val DeadDown = 31
  val DeadLeft = 32
  val DeadUp = 33
  val DeadRight = 34
  val Morphed = 35
  val Zombie = 36
  val Count = 37

/** The sounds of the game (SND_Id). */
object Sound:
  val Bad = 0
  val Drop = 1
  val NewBomb = 2
  val NewKick = 3
  val NewPump = 4
  val NewRc = 5
  val MoreFire = 6
  val Dead = 7
  val Expl = 8
  val Kick = 9
  val Pump = 10
  val Ouch = 11
  val Intro = 12
  val Appl = 13
  val Appl2 = 14
  val Butt = 15
  val Shoot = 16
  val Invis = 17
  val Invinc = 18
  val NewTele = 19
  val Tele = 20
  val Inj = 21
  val MiniBomb = 22
  val Won = 23
  val Haunt = 24
  val Spiral = 25
  val SpBomb = 26
  val Slide = 27
  val Finale = 28
  val Warn = 29
  val Stun = 30
  val Whirl = 31
  val Compound = 32
  val Tele1 = 33
  val Tele2 = 34
  val Holy = 35
  val EnCloak = 36
  val DeCloak = 37
  val Fast = 38
  val Slow = 39
  val Slay = 40
  val Life = 41
  val NewCloak = 42
  val BombMorph = 43
  val Count = 56

  /** Where a sound comes from: 0 on the left of the map, 15 on the right. */
  val MaxPosition = 15
  val MiddlePosition = 7

  /** The position of a sound for a place on the map, in pixels. */
  def position(x: Int): Int = x / (PixW / MaxPosition)

/** A sound that the game asked for during a frame. */
final case class SoundEvent(play: Boolean, sound: Int, position: Int)

/** A text on the status bar: the place, the style (the flags of the original) and the text. */
final class TextBox private[sim] (val x: Int, val y: Int, val w: Int, val h: Int):
  var flags = 0
  var text = ""

/** What the screen of the original shows, and the sounds it plays: the sprites in the order in
  * which they are drawn, the squares of the map, the status bar.
  *
  * Nothing here changes the rules. One object serves a whole game: like in the original, the
  * sprites of the players and the status bar stay from one level to the next.
  *
  * @param names
  *   the names of the players, for the messages
  */
final class Display(val names: Vector[String]):

  import Display.*

  private val numPlayer = names.length

  // ---- sprites (sprite.c) ----

  // sorted by y + ysort; the sprite drawn last is on top
  private val list = mutable.ArrayBuffer.empty[Sprite]

  /** The sprites in the order in which the original draws them. */
  def sprites: collection.IndexedSeq[Sprite] = list

  private def key(s: Sprite): Int = s.y + s.ysort

  private def indexOf(s: Sprite): Int = list.indexWhere(_ eq s)

  private def swap(i: Int, j: Int): Unit =
    val s = list(i)
    list(i) = list(j)
    list(j) = s

  /** CreateSprite: before the first sprite that is lower on the screen. */
  private def create(kind: Int, ysort: Int, index: Int, x: Int, y: Int, anime: Int, mode: Int) =
    val s = new Sprite(kind, ysort, index)
    s.x = x
    s.y = y
    s.anime = anime
    s.mode = mode
    val at = list.indexWhere(other => key(other) > key(s))
    if at < 0 then list += s else list.insert(at, s)
    s

  /** The sprites of the players: made once, when the game starts. */
  val playerSprites: Vector[Sprite] =
    Vector.tabulate(numPlayer)(p => create(Sprite.Player, BlockHeight, p, 0, 0, 0, Sprite.Unmapped))

  /** CreateBombSprite */
  private[sim] def createBomb(mini: Boolean, x: Int, y: Int, anime: Int): Sprite =
    create(
      Sprite.Bomb,
      BaseY / 2,
      if mini then Sprite.BombMini else Sprite.BombNormal,
      x,
      y,
      anime,
      Sprite.Mapped
    )

  /** CreatePlayerSprite: one more sprite with the shape and the colours of a player */
  private[sim] def createPlayer(player: Int, x: Int, y: Int, anime: Int): Sprite =
    create(Sprite.Player, BlockHeight, player, x, y, anime, Sprite.Mapped)

  /** CreateTextSprite */
  private[sim] def createText(text: String, x: Int, y: Int, w: Int, h: Int, flags: Int): Sprite =
    val s = create(Sprite.Text, 0, 0, x, y, flags, Sprite.Mapped)
    s.text = text
    s.w = w
    s.h = h
    s

  /** DeleteSprite */
  private[sim] def delete(s: Sprite): Unit =
    val i = indexOf(s)
    if i >= 0 then list.remove(i)

  /** MoveSprite: the sprite keeps its place among the sprites with the same y + ysort. */
  private[sim] def move(s: Sprite, x: Int, y: Int): Unit =
    if s.x != x || s.y != y then
      s.x = x
      if s.y < y then
        s.y = y
        var i = indexOf(s)
        while i + 1 < list.length && key(list(i + 1)) < key(s) do
          swap(i, i + 1)
          i += 1
      else if s.y > y then
        s.y = y
        var i = indexOf(s)
        while i > 0 && key(list(i - 1)) > key(s) do
          swap(i - 1, i)
          i -= 1

  /** ShuffleAllSprites: two sprites at the same height change places at each frame, so that both
    * are seen.
    */
  private[sim] def shuffle(): Unit =
    var i = 0
    while i + 1 < list.length do
      if key(list(i)) == key(list(i + 1)) then swap(i, i + 1)
      i += 1

  // ---- sounds ----

  private val soundList = mutable.ArrayBuffer.empty[SoundEvent]

  /** The sounds asked during the frame played last. */
  def sounds: collection.IndexedSeq[SoundEvent] = soundList

  private[sim] def clearSounds(): Unit = soundList.clear()

  /** SND_Play */
  private[sim] def play(sound: Int, position: Int): Unit =
    soundList += SoundEvent(play = true, sound, position)

  /** SND_Stop */
  private[sim] def stopSound(sound: Int): Unit =
    soundList += SoundEvent(play = false, sound, 0)

  /** SND_Stop (STOP_ALL_SOUNDS): a "stop" of the sound 0 stops them all */
  private[sim] def stopSounds(): Unit =
    soundList += SoundEvent(play = false, Display.StopAllSounds, 0)

  // ---- the squares of the map ----

  private val blocks = Array.fill(MazeW * MazeH)(Nothing)

  /** What the square shows: a tile, or `Display.Explosion` plus the picture of a flame (0 to 15).
    */
  def square(x: Int, y: Int): Int = blocks(y * MazeW + x)

  /** UpdateMaze, for all the squares. */
  private[sim] def drawMap(map: MapState): Unit =
    var y = 0
    while y < MazeH do
      var x = 0
      while x < MazeW do
        val expl = map.explosion(x, y)
        blocks(y * MazeW + x) =
          if (expl & 0x10) != 0 then Explosion + (expl & 0xf) else map.block(x, y)
        x += 1
      y += 1

  /** ConfigScoreMap and DrawMaze: a map that is not the one of a level */
  private[sim] def drawBlocks(block: (Int, Int) => Int): Unit =
    for y <- 0 until MazeH; x <- 0 until MazeW do blocks(y * MazeW + x) = block(x, y)

  // ---- status bar (status.c) ----

  private val score = Array.fill(StatW * StatH)(Nothing)
  private val led = Array.fill(Leds)(Nothing)
  private val boxes = mutable.ArrayBuffer.empty[TextBox]

  /** The tile of the status bar at (x, y): a value of `Display.Sb...`. */
  def scoreTile(x: Int, y: Int): Int = score(y * StatW + x)

  /** The led number x of the clock: `LedOff`, `LedOn`, or the colour of an event of the level. */
  def timeLed(x: Int): Int = led(x)

  /** The texts on the status bar, in the order of their first use. */
  def textBoxes: collection.IndexedSeq[TextBox] = boxes

  private val faceUsed = new Array[Int](numPlayer)
  private val numUsed = new Array[Int](numPlayer)
  private var gameNext = 0
  private var ledCount = 0
  private var defaultMessage = ""
  private val msgQueue = new Array[String](MaxMsg)
  private var numMsg = 0
  private var firstMsg = 0
  private var msgRestore = 0

  private def setScoreBlock(x: Int, y: Int, block: Int): Unit =
    if x >= 0 && x < StatW && y >= 0 && y < StatH then score(y * StatW + x) = block

  private def setTimeLed(x: Int, value: Int): Unit =
    if x >= 0 && x < Leds then led(x) = value

  private def textBox(x: Int, y: Int, w: Int, h: Int, flags: Int, text: String): Unit =
    val box = boxes.find(b => b.x == x && b.y == y && b.w == w && b.h == h).getOrElse {
      val b = new TextBox(x, y, w, h)
      boxes += b
      b
    }
    box.flags = flags
    box.text = text

  private def setStatusText(msg: String): Unit =
    textBox(
      77 * StatWidth / 12,
      79 * StatHeight / 6,
      87 * StatWidth / 12,
      2 * StatHeight / 3,
      TextNormal,
      msg
    )

  /** The number of lives. */
  private def setStatusNumber(pos: Int, value: Int): Unit =
    textBox(
      (12 * pos + 1) * StatWidth / 12,
      79 * StatHeight / 6,
      8 * StatWidth / 12 - 1,
      4 * StatHeight / 6,
      TextNumber,
      ('0' + value).toChar.toString
    )

  /** The number of victories, small, in the corner. */
  private def setStatusNumber2(pos: Int, value: Int): Unit =
    textBox(
      (12 * pos + 1) * StatWidth / 12 - 2,
      79 * StatHeight / 6 - 2,
      4 * StatWidth / 16 - 1,
      2 * StatHeight / 6,
      TextSmallNumber,
      ('0' + value).toChar.toString
    )

  // InitStatusBar
  locally {
    var p = 0
    while p < StatW do
      setScoreBlock(p, 0, SbVoid)
      setScoreBlock(p, 1, SbVoid)
      p += 1
    p = 0
    while p < numPlayer do
      faceUsed(p) = SbPlayer + p
      numUsed(p) = 0
      setScoreBlock(FacePos(p), 0, faceUsed(p))
      setScoreBlock(NumPos(p), 0, SbTextRight)
      setStatusNumber(NumPos(p), numUsed(p))
      p += 1
    setScoreBlock(TextLeft, 0, SbTextLeft)
    p = TextLeft + 1
    while p < TextRight do
      setScoreBlock(p, 0, SbTextMid)
      p += 1
    setScoreBlock(TextRight, 0, SbTextRight)
    setStatusText(defaultMessage)
    p = 0
    while p < Leds do
      setTimeLed(p, LedOn)
      p += 1
    gameNext = TimeStep
    ledCount = Leds
  }

  /** ResetStatusBar: at the start of a level. The clock shows when the level shrinks and when its
    * blocks appear and go away.
    */
  private[sim] def resetStatusBar(players: Array[Player], level: LevelConfig): Unit =
    var p = 0
    while p < numPlayer do
      faceUsed(p) = SbPlayer + p
      numUsed(p) = players(p).lives
      setScoreBlock(FacePos(p), 0, faceUsed(p))
      setStatusNumber(NumPos(p), numUsed(p))
      setStatusNumber2(NumPos(p), players(p).victories)
      p += 1
    defaultMessage = level.name
    numMsg = 0
    setStatusText(defaultMessage)
    p = 0
    while p < Leds do
      setTimeLed(p, LedOn)
      p += 1
    def mark(time: Int, value: Int): Unit =
      if time >= 0 && time < GameTime then setTimeLed(Leds - time / TimeStep, value)
    // getShrinkTimes: each time of the table once, until the end mark or a time 0
    val table = level.shrinkTable
    var i = 0
    var time = -1
    var go = true
    while go do
      while table(i).time == time do i += 1
      time = if table(i).time == 2 * GameTime then 0 else table(i).time
      if time == 0 then go = false else mark(time, LedShrink)
    // getScrambleTimes: first the blocks that go away, in case both are at the same time
    val del = level.scrambleDel.time
    if del != 0 then
      mark(del, LedScrambleDel)
      val draw = level.scrambleDraw.time
      if draw > 0 then mark(draw, LedScrambleDraw)
      else if draw < 0 then mark(-draw, LedScrambleDel)
    gameNext = TimeStep
    ledCount = Leds

  /** ResetStatusBar without its flag: between the levels. The large numbers show the victories, and
    * the clock is full.
    */
  private[sim] def resetStatusBar(players: Array[Player], msg: String): Unit =
    var p = 0
    while p < numPlayer do
      faceUsed(p) = SbPlayer + p
      numUsed(p) = players(p).victories
      setScoreBlock(FacePos(p), 0, faceUsed(p))
      setStatusNumber(NumPos(p), numUsed(p))
      setStatusNumber2(NumPos(p), players(p).victories)
      p += 1
    defaultMessage = msg
    numMsg = 0
    setStatusText(defaultMessage)
    p = 0
    while p < Leds do
      setTimeLed(p, LedOn)
      p += 1

  /** UpdateStatusBar: the faces, the lives, the clock and the messages, once per frame. */
  private[sim] def updateStatusBar(players: Array[Player], gameTime: Int): Unit =
    var p = 0
    while p < numPlayer do
      val ps = players(p)
      val aborts = ps.abort != PlayerConst.AbortNone
      val newFace =
        if ps.dying != 0 || ps.lives == 0 then SbDead + p
        else if ps.illness != ps.health then (if aborts then SbSickAbort else SbSick) + p
        else (if aborts then SbAbort else SbPlayer) + p
      if faceUsed(p) != newFace then
        faceUsed(p) = newFace
        setScoreBlock(FacePos(p), 0, newFace)
      if numUsed(p) != ps.lives then
        numUsed(p) = ps.lives
        setStatusNumber(NumPos(p), numUsed(p))
        setStatusNumber2(NumPos(p), ps.victories)
      p += 1
    if gameTime > gameNext then
      gameNext += TimeStep
      ledCount -= 1
      setTimeLed(ledCount, LedOff)
    if numMsg != 0 then
      msgRestore += 1
      if msgRestore >= MsgDelay(numMsg) then
        numMsg -= 1
        if numMsg != 0 then
          firstMsg = (firstMsg + 1) % MaxMsg
          setStatusText(msgQueue(firstMsg))
          msgRestore = 0
        else setStatusText(defaultMessage)

  /** SetMessage: a message that stays (`perm`), or one that waits for its turn and then goes. */
  private[sim] def setMessage(msg: String, perm: Boolean): Unit =
    if perm then
      setStatusText(msg)
      numMsg = 0
    else
      var m = 0
      if numMsg == 0 then
        firstMsg = 0
        msgRestore = 0
        setStatusText(msg)
      else m = (firstMsg + numMsg) % MaxMsg
      msgQueue(m) = msg
      numMsg += 1
      if numMsg > MaxMsg then
        numMsg -= 1
        firstMsg = (firstMsg + 1) % MaxMsg

  /** ResetMessage */
  private[sim] def resetMessage(): Unit =
    setStatusText(if numMsg > 0 then msgQueue(firstMsg) else defaultMessage)

  // ---- the scene, as the oracle writes it ----

  /** The scene as the oracle writes it with `scene=1`: the same numbers in the same order. */
  def scene: StateBuffer =
    val out = new StateBuffer
    blocks.foreach(out.put)
    score.foreach(out.put)
    led.foreach(out.put)
    out.put(boxes.length)
    boxes.foreach { box =>
      out.put(box.x)
      out.put(box.y)
      out.put(box.w)
      out.put(box.h)
      out.put(box.flags)
      out.put(box.text.length)
      box.text.foreach(c => out.put(c.toInt & 0xff))
    }
    out.put(list.length)
    list.foreach { s =>
      out.put(s.kind)
      out.put(s.mode)
      out.put(s.x)
      out.put(s.y)
      out.put(s.ysort)
      out.put(s.anime)
      out.put(s.index)
    }
    out.put(soundList.length)
    soundList.foreach { e =>
      out.put(if e.play then 1 else 0)
      out.put(e.sound)
      out.put(e.position)
    }
    out

object Display:
  /** Nothing was drawn there yet. */
  val Nothing = -1

  /** A square with a flame shows this plus the picture of the flame. */
  val Explosion = 256

  // the status bar: 20 tiles of 48 by 48 pixels, then a line of 60 leds
  /** the sound number that means "all the sounds" in a stop */
  val StopAllSounds = 0

  val StatW = 20
  val StatH = 2
  val StatWidth = 6 * BaseX
  val StatHeight = 8 * BaseY
  val LedWidth = 2 * BaseX
  val LedHeight = 8 * BaseY / 3
  val Leds = 4 * MazeW

  /** One led of the clock goes off each time this number of frames is over. */
  val TimeStep = 48

  // BMScoreTile: the faces are one tile per player
  val SbVoid = 0
  val SbTextLeft = 1
  val SbTextMid = 2
  val SbTextRight = 3
  val SbDead = 4
  val SbSick = 4 + MaxPlayer
  val SbPlayer = 4 + 2 * MaxPlayer
  val SbAbort = 4 + 3 * MaxPlayer
  val SbSickAbort = 4 + 4 * MaxPlayer

  val LedOff = 0
  val LedOn = 1
  val LedShrink = 2
  val LedScrambleDraw = 3
  val LedScrambleDel = 4

  // the styles of the texts: flags of the original (FF_...)
  val TextNumber = 0xc
  val TextNormal = 0xd
  val TextSmallNumber = 0xe

  private val FacePos = Array(0, 2, 4, 14, 16, 18)
  private val NumPos = Array(1, 3, 5, 15, 17, 19)
  private val TextLeft = 6
  private val TextRight = 13

  private val MaxMsg = 8
  private val MsgDelay = Array(-1, 50, 40, 20, 12, 7, 7, 7, 7)
