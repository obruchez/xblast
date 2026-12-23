// From bomb.h and bomb.c of XBlast TNT 2.10.4, (C) by Oliver Vogel and the XBlast TNT team.
// GPL-2.0-or-later.
package org.bruchez.olivier.xblast.sim

import BombTime.*
import Geom.*

/** A bomb on the map, or its explosion (Explosion). */
final class Bomb:
  /** who dropped it; null for a hidden bomb */
  var player: Player | Null = null
  var range = 0
  var x = 0
  var y = 0
  var dx = 0
  var dy = 0
  var dir = 0
  var malfunction = 0
  var count = 0
  var countslower = 0
  var countslower2 = 0
  var blink = 0
  var bombType = 0
  var typeExtr = 0
  var burnOut = 0
  var anime = 0
  var nextAnime = 0
  var isMorphed = 0
  var isSniping = 0
  var stop = 0
  var jump = 0

  /** The original only blinks and animates a bomb that has a sprite. Bombs that explode at once
    * have none, and the sprite goes away when the explosion starts.
    */
  var sprite: Sprite | Null = null
  def hasSprite: Boolean = sprite != null

  /** the next bomb of the list */
  var next: Bomb | Null = null

  /** The state, as the oracle writes it. */
  private[sim] def dump(out: StateBuffer): Unit =
    val owner = player
    out.put(if owner == null then -1 else owner.index)
    out.put(range)
    out.put(x)
    out.put(y)
    out.put(dx)
    out.put(dy)
    out.put(dir)
    out.put(malfunction)
    out.put(count)
    out.put(countslower)
    out.put(countslower2)
    out.put(blink)
    out.put(bombType)
    out.put(typeExtr)
    out.put(burnOut)
    out.put(anime)
    out.put(nextAnime)
    out.put(isMorphed)
    out.put(isSniping)
    out.put(stop)
    out.put(jump)

/** All the bombs of a level. */
final class Bombs(game: Game):

  private val display = game.display

  private val level = game.level
  private def map = game.map
  private def rng = game.rng

  // the bombs, oldest first: a linked list like in the original, because bombs are added and
  // removed while the list is walked
  private var exploList: Bomb | Null = null
  private var explEnd: Bomb | Null = null
  // where the bombs are. Like the map, the original uses this table without checking x and
  // y: a player who walks out of the map on the left comes back on the right, one square after
  // the last column, and can drop a bomb there. Like in the oracle, the table has room before
  // and after it.
  private val BombBase = MapState.Guard
  private val bombMem = new Array[Bomb | Null](MapState.Guard + MazeW * MazeH + MapState.Guard)
  private var numExpl = 0

  /** The "changedirectionathalf" bomb changes this during a level. */
  private var initialBombDir = level.initialBombDir
  private val curBombTime = level.fuseTime
  private var nextNasty = level.nextNasty
  private val defaultBmt = level.defaultBomb
  private val slowMotionBurst = level.slowMotionBurst

  private val doBombClick: Bomb => Unit = clickFunction(level.bombClick)
  private val doWallClick: Bomb => Unit = clickFunction(level.wallClick)
  private val doPlayerClick: Bomb => Unit = clickFunction(level.playerClick)

  /** bombMaze[x][y] of the original */
  private def bombAt(x: Int, y: Int): Bomb | Null =
    val i = BombBase + x * MazeH + y
    if i >= 0 && i < bombMem.length then bombMem(i) else null

  private def bombSet(x: Int, y: Int, bomb: Bomb | Null): Unit =
    val i = BombBase + x * MazeH + y
    if i >= 0 && i < bombMem.length then bombMem(i) = bomb

  private def abs(v: Int): Int = if v < 0 then -v else v

  /** The oldest bomb; the others follow with `next`. For the bots. */
  private[sim] def firstBomb: Bomb | Null = exploList

  /** The start direction of the bombs, as it is now. For the bots. */
  private[sim] def currentInitialBombDir: Int = initialBombDir

  /** NumberOfExplosions */
  def numberOfExplosions: Int = numExpl

  /** CheckBomb: a bomb that has not exploded yet. */
  def checkBomb(x: Int, y: Int): Boolean =
    val bomb = bombAt(x, y)
    bomb != null && bomb.count < 0

  // ---- explosions ----

  /** OneExplAt: the flames of one frame, from distance ri to distance ra. */
  private def oneExplAt(x: Int, y: Int, ra: Int, ri: Int, bomb: Bomb): Unit =
    def arm(dx: Int, dy: Int, flag: Int, middle: Int, inner: Int, outer: Int): Unit =
      if (bomb.burnOut & flag) == 0 then
        var i = 0
        while i <= ra && map.checkMazeOpen(x + i * dx, y + i * dy) do
          if i >= ri then
            val value =
              if i != ri && i != ra then middle
              else if i != ri then outer
              else if i == ra then 0x10
              else inner
            map.setExplBlock(x + i * dx, y + i * dy, value)
          i += 1
        if i < ri then bomb.burnOut |= flag
        if i <= ra && map.checkMazeExtra(x + i * dx, y + i * dy) then
          map.setMazeBlock(x + i * dx, y + i * dy, Tile.ExtraOpen)
    arm(1, 0, BoRight, 0x1a, 0x12, 0x18)
    arm(-1, 0, BoLeft, 0x1a, 0x18, 0x12)
    arm(0, -1, BoUp, 0x15, 0x11, 0x14)
    arm(0, 1, BoDown, 0x15, 0x14, 0x11)

  /** DelExplosion: the end of a bomb. */
  /** DeleteAllExplosions: the end of a level. */
  private[sim] def deleteAllExplosions(): Unit =
    while exploList != null do delExplosion(exploList.nn)

  private def delExplosion(bomb: Bomb): Unit =
    val owner = bomb.player
    if owner != null then
      owner.bombs += 1
      if bomb.isMorphed != 0 then
        owner.morphed = 0
        owner.x = bomb.x * BlockWidth
        owner.y = (bomb.y - 1) * BlockHeight
        owner.numExtras -= 1
      if bomb.isSniping != 0 then
        owner.sniping = 0
        owner.numExtras -= 1
    val x = bomb.x
    val y = bomb.y
    val r = bomb.range
    bombSet(x, y, null)
    numExpl -= 1
    def blast(dx: Int, dy: Int): Unit =
      var i = 0
      var done = false
      while !done && i <= r do
        if !map.checkMazeFree2(x + i * dx, y + i * dy) then
          map.blastExtraBlock(x + i * dx, y + i * dy)
          done = true
        i += 1
    blast(1, 0)
    blast(-1, 0)
    blast(0, 1)
    blast(0, -1)
    dropSprite(bomb)
    // take it out of the list
    if bomb eq exploList then
      exploList = bomb.next
      if exploList == null then explEnd = null
    else
      var hilf = exploList
      var found = false
      while !found && hilf != null && hilf.next != null do
        if hilf.next eq bomb then
          if explEnd eq bomb then explEnd = hilf
          hilf.next = bomb.next
          found = true
        else hilf = hilf.next

  /** DeleteBombAt */
  def deleteBombAt(x: Int, y: Int): Unit =
    val bomb = bombAt(x, y)
    if bomb != null then delExplosion(bomb)

  // ---- what a moving bomb does when it hits a bomb, a wall or a player ----

  private val turnClockwise = Array(Dir.Stop, Dir.Right, Dir.Up, Dir.Left, Dir.Down, Dir.Default)
  private val turnAnticlockwise =
    Array(Dir.Stop, Dir.Left, Dir.Down, Dir.Right, Dir.Up, Dir.Default)
  private val turnOpposite = Array(Dir.Stop, Dir.Down, Dir.Right, Dir.Up, Dir.Left, Dir.Default)

  private def clickFunction(index: Int): Bomb => Unit =
    LevelConfig.bombClickNames(index) match
      case "anticlockwise" => bombClickAnticlockwise
      case "clockwise"     => bombClickClockwise
      case "contact"       => bombClickContact
      case "initial"       => bombClickInitial
      case "randomdir"     => bombClickRandomdir
      case "rebound"       => bombClickRebound
      case "snooker"       => bombClickSnooker
      case "split"         => bombClickSplit
      case "thru"          => _ => ()
      case _               => bombClickNone

  private def bombClickNone(bomb: Bomb): Unit =
    bomb.dir = Dir.Stop
    bomb.dx = 0
    bomb.dy = 0

  private def bombClickInitial(bomb: Bomb): Unit =
    initialBombDir match
      case Dir.Stop =>
        bomb.dx = 0
        bomb.dy = 0
      case Dir.Right =>
        if map.checkMazeFree(bomb.x + 1, bomb.y) then bomb.dx = BombVx
        bomb.dy = 0
      case Dir.Left =>
        if map.checkMazeFree(bomb.x - 1, bomb.y) then bomb.dx = -BombVx
        bomb.dy = 0
      case Dir.Down =>
        bomb.dx = 0
        if map.checkMazeFree(bomb.x, bomb.y + 1) then bomb.dy = BombVy
      case Dir.Up =>
        bomb.dx = 0
        if map.checkMazeFree(bomb.x, bomb.y - 1) then bomb.dy = -BombVy
      case _ => ()
    bomb.dir = initialBombDir

  private def bombClickSnooker(bomb: Bomb): Unit =
    val dir = bomb.dir
    bomb.dir = Dir.Stop
    bomb.dx = 0
    bomb.dy = 0
    dir match
      case Dir.Up    => moveBomb(bomb.x, bomb.y - 1, dir)
      case Dir.Left  => moveBomb(bomb.x - 1, bomb.y, dir)
      case Dir.Down  => moveBomb(bomb.x, bomb.y + 1, dir)
      case Dir.Right => moveBomb(bomb.x + 1, bomb.y, dir)
      case _         => ()

  private def bombClickContact(bomb: Bomb): Unit =
    bomb.dir = Dir.Stop
    bomb.dx = 0
    bomb.dy = 0
    bomb.count = 0

  private def bombClickClockwise(bomb: Bomb): Unit =
    bomb.dx = 0
    bomb.dy = 0
    bomb.dir = turnClockwise(bomb.dir)

  private def bombClickAnticlockwise(bomb: Bomb): Unit =
    bomb.dx = 0
    bomb.dy = 0
    bomb.dir = turnAnticlockwise(bomb.dir)

  private def bombClickRandomdir(bomb: Bomb): Unit =
    bomb.dx = 0
    bomb.dy = 0
    bomb.dir = rng.number(4) + 1

  private def bombClickSplit(bomb: Bomb): Unit =
    bomb.dir = turnOpposite(bomb.dir)
    spreXDir(bomb.x + 1, bomb.y + 1, bomb.range, defaultBmt, 0, turnClockwise(bomb.dir))
    spreXDir(bomb.x - 1, bomb.y - 1, bomb.range, defaultBmt, 0, turnAnticlockwise(bomb.dir))

  private def bombClickRebound(bomb: Bomb): Unit =
    bomb.dir = turnOpposite(bomb.dir)

  // ---- moving bombs ----

  /** HauntBomb: a bomb at rest starts to move on its own. */
  private def hauntBomb(bomb: Bomb): Unit =
    if bomb.dir == Dir.Stop && !game.logic.checkPlayerNear(bomb.x, bomb.y) then
      rng.number(4) match
        case 0 =>
          bomb.dir = Dir.Up
          bomb.dx = 0
        case 1 =>
          bomb.dir = Dir.Down
          bomb.dx = 0
        case 2 =>
          bomb.dir = Dir.Left
          bomb.dy = 0
        case _ =>
          bomb.dir = Dir.Right
          bomb.dy = 0
      display.play(Sound.Haunt, Sound.MiddlePosition)

  private def slideSound(bomb: Bomb): Unit =
    display.play(Sound.Slide, Sound.position(bomb.x * BlockWidth))

  private def dropSprite(bomb: Bomb): Unit =
    val s = bomb.sprite
    if s != null then
      display.delete(s)
      bomb.sprite = null

  private def moveBombUp(bomb: Bomb): Unit =
    val tt = (bomb.y - 1 + MazeH) % MazeH
    if bomb.dy == 0 && !map.checkMazeFree(bomb.x, tt) then doWallClick(bomb)
    else if bomb.dy <= 0 && checkBomb(bomb.x, tt) then doBombClick(bomb)
    else
      bomb.dy -= BombVy
      if bomb.dy <= -BlockHeight / 2 then
        slideSound(bomb)
        bombSet(bomb.x, bomb.y, null)
        bomb.dy += BlockHeight
        bomb.y = tt
        bombSet(bomb.x, bomb.y, bomb)

  private def moveBombDown(bomb: Bomb): Unit =
    val tt = (bomb.y + 1 + MazeH) % MazeH
    if bomb.dy == 0 && !map.checkMazeFree(bomb.x, tt) then doWallClick(bomb)
    else if bomb.dy >= 0 && checkBomb(bomb.x, tt) then doBombClick(bomb)
    else
      bomb.dy += BombVy
      if bomb.dy >= BlockHeight / 2 then
        slideSound(bomb)
        bombSet(bomb.x, bomb.y, null)
        bomb.dy -= BlockHeight
        bomb.y = tt
        bombSet(bomb.x, bomb.y, bomb)

  private def moveBombRight(bomb: Bomb): Unit =
    val tt = (bomb.x + 1 + MazeW) % MazeW
    if bomb.dx == 0 && !map.checkMazeFree(tt, bomb.y) then doWallClick(bomb)
    else if bomb.dx >= 0 && checkBomb(tt, bomb.y) then doBombClick(bomb)
    else
      bomb.dx += BombVx
      if bomb.dx >= BlockWidth / 2 then
        slideSound(bomb)
        bombSet(bomb.x, bomb.y, null)
        bomb.dx -= BlockWidth
        bomb.x = tt
        bombSet(bomb.x, bomb.y, bomb)

  private def moveBombLeft(bomb: Bomb): Unit =
    val tt = (bomb.x - 1 + MazeW) % MazeW
    if bomb.dx == 0 && !map.checkMazeFree(tt, bomb.y) then doWallClick(bomb)
    else if bomb.dx <= 0 && checkBomb(tt, bomb.y) then doBombClick(bomb)
    else
      bomb.dx -= BombVx
      if bomb.dx <= -BlockWidth / 2 then
        slideSound(bomb)
        bombSet(bomb.x, bomb.y, null)
        bomb.dx += BlockWidth
        bomb.x = tt
        bombSet(bomb.x, bomb.y, bomb)

  /** The search bomb turns towards a player of another team who is close. */
  private def searchBomb(bomb: Bomb): Unit =
    val players = game.players
    val owner = bomb.player
    def target(ps: Player) = ps.lives != 0 && (owner == null || ps.team != owner.team)
    val bwX = bomb.x * BlockWidth
    val bwY = (bomb.y - 1) * BlockHeight
    if bomb.dir == Dir.Up || bomb.dir == Dir.Down then
      if bomb.dy == 0 then
        var tt = 0
        var done = false
        while !done && tt < players.length do
          val ps = players(tt)
          if target(ps) then
            val difX = bwX - ps.x
            if abs(difX) <= BombSearchX && abs(bwY - ps.y) < BlockHeight then
              if difX > 0 && map.checkMazeFree(bomb.x - 1, bomb.y) then
                bomb.dir = Dir.Left
                done = true
              else if difX < 0 && map.checkMazeFree(bomb.x + 1, bomb.y) then
                bomb.dir = Dir.Right
                done = true
          tt += 1
    else if bomb.dir == Dir.Left || bomb.dir == Dir.Right then
      if bomb.dx == 0 then
        var tt = 0
        var done = false
        while !done && tt < players.length do
          val ps = players(tt)
          if target(ps) then
            val difY = bwY - ps.y
            if abs(difY) <= BombSearchY && abs(bwX - ps.x) < BlockWidth then
              if difY > 0 && map.checkMazeFree(bomb.x, bomb.y - 1) then
                bomb.dir = Dir.Up
                done = true
              else if difY < 0 && map.checkMazeFree(bomb.x, bomb.y + 1) then
                bomb.dir = Dir.Down
                done = true
          tt += 1

  /** DoBombs: one frame for every bomb that has not exploded. */
  private[sim] def doBombs(): Unit =
    var bombToHaunt = -1
    if level.hauntFactor != HauntNone then
      bombToHaunt = rng.number(level.hauntFactor)
      if bombToHaunt > 6 then bombToHaunt = -1
    var bomb = exploList
    while bomb != null do
      if bomb.count == 0 then
        val s = bomb.sprite
        if s != null then
          bomb.anime = MaxBombAnime - 1
          s.anime = bomb.anime
          s.mode = Sprite.Mapped
          display.move(s, bomb.x * BlockWidth, bomb.y * BlockHeight)
      else if bomb.count < 0 then
        if level.hauntFactor != HauntNone then
          if bombToHaunt == 0 then hauntBomb(bomb)
          bombToHaunt -= 1
        if bomb.stop != 0 && bomb.dx == 0 && bomb.dy == 0 then
          bomb.dir = Dir.Stop
          bomb.stop = 0
        if bomb.jump == 1 then bomb.dir = Dir.Stop
        if bomb.bombType == BombType.Search && bomb.dir != Dir.Stop then searchBomb(bomb)
        if bomb.isSniping == 0 then
          bomb.dir match
            case Dir.Up =>
              moveBombUp(bomb)
              if bomb.jump > 0 then
                bomb.bombType = BombType.Short
                if bomb.dy <= -BlockHeight / 2 then
                  bombSet(bomb.x, bomb.y, null)
                  bomb.dy += BlockHeight
                  bomb.y -= 1
                  bombSet(bomb.x, bomb.y, bomb)
                bomb.dy -= BombVy
                if bomb.y <= 1 then bomb.dy = 0
                bomb.jump -= 1
            case Dir.Down =>
              moveBombDown(bomb)
              if bomb.jump > 0 then
                bomb.bombType = BombType.Short
                if bomb.dy >= BlockHeight / 2 then
                  bombSet(bomb.x, bomb.y, null)
                  bomb.dy -= BlockHeight
                  bomb.y += 1
                  bombSet(bomb.x, bomb.y, bomb)
                bomb.dy += BombVy
                if bomb.y >= MazeH - 2 then bomb.dy = 0
                bomb.jump -= 1
            case Dir.Right =>
              moveBombRight(bomb)
              if bomb.jump > 0 then
                if bomb.dx >= BlockWidth / 2 then
                  bombSet(bomb.x, bomb.y, null)
                  bomb.dx -= BlockWidth
                  bomb.x += 1
                  bombSet(bomb.x, bomb.y, bomb)
                bomb.dx += BombVx
                if bomb.x >= MazeW - 2 then bomb.dx = 0
                bomb.jump -= 1
            case Dir.Left =>
              moveBombLeft(bomb)
              if bomb.jump > 0 then
                if bomb.dx <= -BlockWidth / 2 then
                  bombSet(bomb.x, bomb.y, null)
                  bomb.dx += BlockWidth
                  bomb.x -= 1
                  bombSet(bomb.x, bomb.y, bomb)
                bomb.dx -= BombVx
                if bomb.x <= 1 then bomb.dx = 0
                bomb.jump -= 1
            case _ => ()
        else
          // a sniper steers its bomb
          val owner = bomb.player
          (if owner != null then owner.dSoll else bomb.dir) match
            case Dir.Up    => moveBombUp(bomb)
            case Dir.Down  => moveBombDown(bomb)
            case Dir.Right => moveBombRight(bomb)
            case Dir.Left  => moveBombLeft(bomb)
            case _         => ()
        val s = bomb.sprite
        if s != null then
          display.move(s, bomb.x * BlockWidth + bomb.dx, bomb.y * BlockHeight + bomb.dy)
        val rider = bomb.player
        if bomb.isMorphed != 0 && rider != null then
          rider.x = bomb.dx + bomb.x * BlockWidth
          rider.y = bomb.dy + (bomb.y - 1) * BlockHeight
          display.move(display.playerSprites(rider.index), rider.x, rider.y + BaseY)
        if map.checkExplosion(bomb.x, bomb.y) then bomb.count = 0
        if s != null then
          if bomb.blink + bomb.count == 0 then
            s.mode = Sprite.Mapped | Sprite.Masked
            bomb.blink = bomb.blink >> 1
          else s.mode = Sprite.Mapped
          if bomb.count == bomb.nextAnime then
            bomb.anime += 1
            bomb.nextAnime += curBombTime / (MaxBombAnime - 1)
            s.anime = bomb.anime
        if bomb.count == -3 && (bomb.malfunction != 0 || rng.number(BombErrorProb) == 0) then
          bomb.malfunction = 0
          bomb.count = -Normal * (2 + rng.number(BombDelay))
          bomb.blink = Normal >> 1
      bomb = bomb.next

  /** StopPlayersBombs */
  def stopPlayersBombs(ps: Player): Int =
    var n = 0
    var bomb = exploList
    while bomb != null do
      if bomb.count < 0 && (bomb.player eq ps) then
        bomb.stop = 1
        n += 1
      bomb = bomb.next
    n

  /** IgnitePlayersBombs */
  def ignitePlayersBombs(ps: Player): Int =
    var n = 0
    var bomb = exploList
    while bomb != null do
      if bomb.count < 0 && (bomb.player eq ps) then
        bomb.count = 0
        n += 1
      bomb = bomb.next
    n

  /** IgniteAllBombs */
  def igniteAllBombs(): Int =
    var n = 0
    var bomb = exploList
    while bomb != null do
      if bomb.count < 0 then
        bomb.count = 0
        n += 1
      bomb = bomb.next
    n

  /** IgniteBombs: a bomb in the flames of another one explodes. */
  private[sim] def igniteBombs(): Unit =
    var bomb = exploList
    while bomb != null do
      if bomb.count < 0 && map.checkExplosion(bomb.x, bomb.y) then bomb.count = 0
      bomb = bomb.next

  /** DoExplosions: one frame for every bomb, exploding or not. */
  private[sim] def doExplosions(): Unit =
    var bomb = exploList
    while bomb != null do
      val nextBomb = bomb.next
      var deleted = false
      if bomb.count >= 0 then
        val rider = bomb.player
        if bomb.count == 0 && bomb.isMorphed != 0 && rider != null then rider.morphed = 3
        if bomb.burnOut == BoTotal || bomb.count >= 2 * bomb.range + 2 then
          delExplosion(bomb)
          deleted = true
        else
          val hilf = bomb.count
          if hilf == 0 then
            if map.checkMazeFree(bomb.x, bomb.y) then map.setMazeBlock(bomb.x, bomb.y, Tile.Burned)
            val small = bomb.range == 1 || bomb.bombType == BombType.Firecracker ||
              bomb.bombType == BombType.Firecracker2
            display.play(
              if small then Sound.MiniBomb else Sound.Expl,
              Sound.position(bomb.x * BlockWidth)
            )
          oneExplAt(
            bomb.x,
            bomb.y,
            math.min(bomb.range, hilf),
            math.max(0, hilf - bomb.range),
            bomb
          )
      if deleted then bomb = nextBomb
      else if specialBomb(bomb) then
        if slowMotionBurst != 0 then
          val tick = if bomb.countslower2 % slowMotionBurst == 0 then 1 else 0
          if bomb.count > 0 then bomb.count += tick else bomb.count += 1
          bomb.countslower += tick
          bomb.countslower2 += 1
        else bomb.count += 1
        if bomb.count == 2 then dropSprite(bomb)
        bomb = bomb.next
      else
        // the bomb removed itself: go on with the bomb that came after it before
        bomb = nextBomb

  // ---- special bombs ----

  /** SpreadExplosion */
  private def spread(lx: Int, ly: Int, range: Int, bombType: Int, typeExtr: Int): Unit =
    spreXDir(lx, ly, range, bombType, typeExtr, Dir.Stop)

  /** SpreXDir */
  private def spreXDir(lx: Int, ly: Int, range: Int, bombType: Int, typeExtr: Int, dir: Int): Unit =
    if lx < MazeW && lx > -1 && ly < MazeH && ly > -1 && !map.checkMazeSolid(lx, ly) then
      newExplosion(null, lx, ly, range, false, false, bombType, typeExtr, dir)

  /** MoveBlockFromTo */
  private def moveBlockFromTo(sx: Int, sy: Int, dx: Int, dy: Int): Unit =
    if sx > 0 && sx < MazeW - 1 && sy > 0 && sy < MazeH - 1 && dx > 0 && dx < MazeW - 1 &&
      dy > 0 && dy < MazeH - 1 && map.checkMazeWall(sx, sy) && map.checkMazeFree(dx, dy)
    then
      game.logic.killPlayerAt(dx, dy)
      deleteBombAt(dx, dy)
      map.setMazeBlock(sx, sy, Tile.Free)
      map.setMazeBlock(dx, dy, Tile.Block)

  /** doSpecialBombFunction: what the type of a bomb does each frame. False when the bomb removed
    * itself.
    */
  private def specialBomb(bomb: Bomb): Boolean =
    import BombType.*
    val x = bomb.x
    val y = bomb.y
    val r = bomb.range
    val c = bomb.count
    val atDrop = c == -curBombTime
    bomb.bombType match
      case Napalm =>
        if c == 0 then
          bomb.bombType = Normal
          var i = -2
          while i <= 2 do
            spread(x + i, y, r / (abs(i) + 1), BlastNow, 0)
            spread(x, y + i, r / (abs(i) + 1), BlastNow, 0)
            i += 1
        true
      case Firecracker | Firecracker2 =>
        if c >= 1 then
          if bomb.bombType == Firecracker && rng.number(10) == 0 then bomb.typeExtr = -5
          val nasty = bomb.typeExtr
          var i = -1
          while i <= 1 do
            if nasty < 2 || rng.number(1 + nasty) == 0 then
              spread(x + i, y, 1, Firecracker2, nasty + 1)
            if nasty < 2 || rng.number(1 + nasty) == 0 then
              spread(x, y + i, 1, Firecracker2, nasty + 1)
            i += 1
          bomb.bombType = Normal
        true
      case Construction =>
        if c == 1 then
          delExplosion(bomb)
          if !game.logic.checkPlayerNear(x, y) then
            map.setMazeBlock(x, y, Tile.Extra)
            map.setBlockExtra(x, y, Tile.Free)
          false
        else true
      case ThreeBombs =>
        if atDrop then
          spread(x - 2, y, r, defaultBmt, 0)
          spread(x + 2, y, r, defaultBmt, 0)
        true
      case Grenade =>
        if r > 0 && c == -1 then
          if r == 1 then
            spread(x - 1, y - 1, 0, BlastNow, 0)
            spread(x + 1, y - 1, 0, BlastNow, 0)
            spread(x - 1, y + 1, 0, BlastNow, 0)
            spread(x + 1, y + 1, 0, BlastNow, 0)
          else
            var i = -(r - 1)
            while i <= r - 1 do
              var j = -(r - 1)
              while j <= r - 1 do
                spread(x + i, y + j, 1, BlastNow, 0)
                j += 1
              i += 1
        true
      case TriangleBombs =>
        if c == -curBombTime + 2 then
          val i = rng.number(2) * 4 - 2
          val j = rng.number(2) * 4 - 2
          spread(x + i, y, r, Normal, 0)
          spread(x, y + j, r, Normal, 0)
          bomb.bombType = Normal
        true
      case Destruction =>
        if c == 1 then
          delExplosion(bomb)
          var i = -1
          while i <= 1 do
            if x + i < MazeW - 1 && map.checkMaze(x + i, y) && x + i > 0 then
              map.setMazeBlock(x + i, y, Tile.Free)
            if y + i < MazeH - 1 && map.checkMaze(x, y + i) && y + i > 0 then
              map.setMazeBlock(x, y + i, Tile.Free)
            i += 1
          false
        else true
      case Fungus =>
        if c == (-curBombTime) * 3 / 5 then
          var i = -1
          while i <= 1 do
            spread(x + i, y, 1, Fungus, 0)
            spread(x, y + i, 1, Fungus, 0)
            i += 1
        true
      case Renovation =>
        if c == 1 then
          moveBlockFromTo(x - 1, y, x - 2, y)
          moveBlockFromTo(x + 1, y, x + 2, y)
          moveBlockFromTo(x, y - 1, x, y - 2)
          moveBlockFromTo(x, y + 1, x, y + 2)
        true
      case Pyro | Pyro2 =>
        if c == 1 then
          var k = 0
          var done = false
          while !done && k < 5 do
            val px = x + rng.number(3) - 1
            val py = y + rng.number(3) - 1
            if bombAt(px, py) == null && map.checkMazeFree(px, py) then
              spread(px, py, 1, Pyro2, 0)
              done = true
            k += 1
        true
      case DiagThreeBombs =>
        if atDrop then
          bomb.bombType = Normal
          spread(x, y, r, Normal, 0)
          spread(x + 1, y + 1, r, Normal, 0)
          spread(x + 2, y + 2, r, Normal, 0)
        true
      case Scissor =>
        if atDrop then
          spread(x + 1, y + 1, r, Normal, 0)
          spread(x + 1, y - 1, r, Normal, 0)
          spread(x + 2, y + 2, r, Normal, 0)
          spread(x + 2, y - 2, r, Normal, 0)
        true
      case Scissor2 =>
        if atDrop then
          spread(x - 1, y + 1, r, Normal, 0)
          spread(x - 1, y - 1, r, Normal, 0)
          spread(x - 2, y + 2, r, Normal, 0)
          spread(x - 2, y - 2, r, Normal, 0)
          bomb.bombType = Normal
        true
      case Parallel =>
        if atDrop then
          var i = -2
          while i <= 2 do
            spread(x + 2 * i, y - i, r / (abs(i) + 1), Normal, 0)
            i += 1
        bomb.bombType = Normal
        true
      case Distance =>
        if atDrop then spread(14 - x, 12 - y, r, Normal, 0)
        bomb.bombType = Normal
        true
      case Lucky =>
        if atDrop then
          val i = x + rng.number(6) + 1
          val j = y + rng.number(5) + 1
          spread(i, j, r, defaultBmt, 0)
        bomb.bombType = Normal
        true
      case Parasol =>
        if atDrop then
          spread(x - 2, y - 1, r, Normal, 0)
          spread(x - 1, y - 2, r, Normal, 0)
          spread(x, y - 3, r, Normal, 0)
          spread(x + 1, y - 2, r, Normal, 0)
          spread(x + 2, y - 1, r, Normal, 0)
        bomb.bombType = Normal
        true
      case Comb =>
        if atDrop then
          spread(x - 2, y, r, Normal, 0)
          spread(x - 2, y - 2, r, Normal, 0)
          spread(x - 1, y, r, Normal, 0)
          spread(x, y - 2, r, Normal, 0)
          spread(x + 1, y, r, Normal, 0)
          spread(x + 2, y, r, Normal, 0)
          spread(x + 2, y - 2, r, Normal, 0)
        bomb.bombType = Normal
        true
      case FarPyro =>
        if atDrop then
          spread(x - 2, y - 2, r, Pyro, 0)
          spread(x + 2, y - 2, r, Pyro, 0)
        bomb.bombType = Pyro
        true
      case Nuclear =>
        if atDrop then
          spread(x + 1, y + 1, r + 15, Grenade, 0)
          spread(x - 1, y + 1, r + 15, Grenade, 0)
          spread(x + 1, y - 1, r + 15, Grenade, 0)
          spread(x - 1, y - 1, r + 15, Grenade, 0)
        bomb.bombType = Grenade
        true
      case ProtectBombs =>
        delExplosion(bomb)
        def wall(wx: Int, wy: Int): Unit =
          if map.checkMazeFree(wx, wy) then
            map.setMazeBlock(wx, wy, Tile.Extra)
            map.setBlockExtra(wx, wy, Tile.Free)
        if x > 0 then wall(x - 1, y)
        if x < MazeW - 1 then wall(x + 1, y)
        if y > 0 then wall(x, y - 1)
        if y < MazeH - 1 then wall(x, y + 1)
        bomb.bombType = Normal
        false
      case RingOfFire =>
        // twelve flames around the bomb, twice
        def at(k: Int) = c == (-curBombTime) * k / 24
        if at(24) || at(12) then spread(x + 1, y - 2, r, BlastNow, 0)
        if at(23) || at(11) then spread(x, y - 2, 0, BlastNow, 0)
        if at(22) || at(10) then spread(x - 1, y - 2, r, BlastNow, 0)
        if at(21) || at(9) then spread(x - 2, y - 1, r, BlastNow, 0)
        if at(20) || at(8) then spread(x - 2, y, 0, BlastNow, 0)
        if at(19) || at(7) then spread(x - 2, y + 1, r, BlastNow, 0)
        if at(18) || at(6) then spread(x - 1, y + 2, r, BlastNow, 0)
        if at(17) || at(5) then spread(x, y + 2, 0, BlastNow, 0)
        if at(16) || at(4) then spread(x + 1, y + 2, r, BlastNow, 0)
        if at(15) || at(3) then spread(x + 2, y + 1, r, BlastNow, 0)
        if at(14) || at(2) then spread(x + 2, y, 0, BlastNow, 0)
        if at(13) || at(1) then spread(x + 2, y - 1, r, BlastNow, 0)
        if at(1) then
          delExplosion(bomb)
          false
        else true
      case Mine =>
        var goboom = 0
        if c >= (-curBombTime) * 1 / 3 then
          val players = game.players
          var p = 0
          while p < players.length do
            val ps = players(p)
            val gridx = (ps.x + (BlockWidth >> 1)) / BlockWidth
            val gridy = (ps.y + (BlockHeight >> 1)) / BlockHeight + 1
            if ps.lives != 0 && abs(gridx - x) <= 1 && abs(gridy - y) <= 1 then goboom += 1
            p += 1
        if c == -2 && goboom <= 0 then bomb.count = -3
        if goboom > 0 then
          delExplosion(bomb)
          spread(x, y, r, BlastNow, 0)
          if r > 2 then
            spread(x - 1, y - 1, 0, BlastNow, 0)
            spread(x - 1, y + 1, 0, BlastNow, 0)
            spread(x + 1, y + 1, 0, BlastNow, 0)
            spread(x + 1, y - 1, 0, BlastNow, 0)
          false
        else true
      case Row | Column =>
        // a row of bombs along the way of the player, or a column across it. The original
        // crashes when such a bomb has no owner; here it does nothing
        val owner = bomb.player
        if owner != null && atDrop then
          val vertical = owner.dIst == Dir.Up || owner.dIst == Dir.Down
          val horizontal = owner.dIst == Dir.Left || owner.dIst == Dir.Right
          val alongY = if bomb.bombType == Row then vertical else horizontal
          val alongX = if bomb.bombType == Row then horizontal else vertical
          if alongY then
            var k = 3
            while k <= 13 do
              spread(x, y - k, r, Normal, 0)
              k += 2
            k = 3
            while k <= 13 do
              spread(x, y + k, r, Normal, 0)
              k += 2
          if alongX then
            var k = 3
            while k <= 13 do
              spread(x - k, y, r, Normal, 0)
              k += 2
            k = 3
            while k <= 13 do
              spread(x + k, y, r, Normal, 0)
              k += 2
        bomb.bombType = Normal
        true
      case Psycho =>
        if atDrop then
          spread(x - 3, y, r, Normal, 0)
          spread(x - 5, y, r, Normal, 0)
          spread(x + 3, y, r, Normal, 0)
          spread(x + 5, y, r, Normal, 0)
        bomb.bombType = Normal
        true
      case ChangeDirectionAtHalf =>
        // every frame, each bomb of this type turns the start direction of all the bombs
        if initialBombDir == Dir.Stop then initialBombDir = Dir.Down
        initialBombDir =
          if initialBombDir == Dir.Up then Dir.Down
          else if initialBombDir == Dir.Left then Dir.Right
          else if initialBombDir == Dir.Down then Dir.Up
          else Dir.Left
        true
      case _ => true

  // ---- new bombs ----

  /** NewPlayerBomb */
  def newPlayerBomb(ps: Player, bombType: Int): Boolean =
    newExplosion(
      ps,
      (ps.x + BlockWidth / 2) / BlockWidth,
      (ps.y + BlockHeight + BlockHeight / 2) / BlockHeight,
      if ps.illness == Health.IllMini then 1 else ps.range,
      ps.remoteControl > 0,
      ps.illness == Health.IllMalfunction,
      bombType,
      0,
      Dir.Default
    )

  /** NewEvilBomb: a hidden bomb of the level. */
  def newEvilBomb(x: Int, y: Int): Boolean =
    newExplosion(null, x, y, 3, false, false, level.evilBomb, 0, Dir.Default)

  /** NewExplosion: puts a bomb on a square, if there is none yet. */
  def newExplosion(
      player: Player | Null,
      x: Int,
      y: Int,
      range: Int,
      remoteControlled: Boolean,
      malfunction: Boolean,
      bombType0: Int,
      typeExtr: Int,
      initialDir: Int
  ): Boolean =
    if bombAt(x, y) != null then return false
    val bomb = new Bomb
    bombSet(x, y, bomb)
    numExpl += 1
    val end = explEnd
    if exploList == null || end == null then exploList = bomb else end.next = bomb
    explEnd = bomb
    bomb.player = player
    bomb.x = x
    bomb.y = y
    bomb.malfunction = if malfunction then 1 else 0
    if player != null then
      bomb.isMorphed = player.morphed
      bomb.isSniping = player.sniping
      if player.sniping != 0 then bomb.count = -GameTime
    bomb.dir = if initialDir == Dir.Default then initialBombDir else initialDir
    val bombType = bombType0 match
      case BombType.Default => defaultBmt
      case BombType.Special => level.specialBomb
      case BombType.Evil    => level.evilBomb
      case other            => other
    bomb.bombType = bombType
    if bombType == BombType.Random then
      bomb.bombType = rng.number(5) match
        case 0 => BombType.Napalm
        case 1 => BombType.Firecracker
        case 2 => BombType.Grenade
        case 3 => BombType.Fungus
        case _ => BombType.Pyro
    bomb.typeExtr = typeExtr
    // a bomb that moves from the start
    if bombType != BombType.Close then
      bomb.dir match
        case Dir.Down  => if map.checkMazeFree(x, y + 1) then bomb.dy = BombVy
        case Dir.Up    => if map.checkMazeFree(x, y - 1) then bomb.dy = -BombVy
        case Dir.Left  => if map.checkMazeFree(x - 1, y) then bomb.dx = -BombVx
        case Dir.Right => if map.checkMazeFree(x + 1, y) then bomb.dx = BombVx
        case _         => ()
    bomb.range = bombType match
      case BombType.Firecracker | BombType.Fungus | BombType.Pyro => 1
      case BombType.Construction                                  => 0
      case BombType.Grenade                                       => range / 2
      case _                                                      => range
    bomb.countslower = -curBombTime
    val instant = bombType == BombType.BlastNow || bombType == BombType.Firecracker2 ||
      bombType == BombType.Pyro2
    if instant then
      bomb.count = 0
      bomb.countslower = 0
    else if remoteControlled then
      bomb.count = -GameTime
      bomb.anime = MaxBombAnime - 2
      bomb.nextAnime = 1
    else if bombType == BombType.Short then
      bomb.count = -curBombTime / 4
      bomb.anime = 3 * MaxBombAnime / 4
      bomb.nextAnime = 1 + curBombTime / (MaxBombAnime - 1) - curBombTime / 4
    else if bomb.isSniping != 0 then bomb.count = -GameTime
    else
      bomb.count = -curBombTime
      bomb.anime = 0
      bomb.nextAnime = 1 + curBombTime / (MaxBombAnime - 1) - curBombTime
    bomb.blink = Normal >> 1
    if !instant then
      // these bombs are shown as small bombs
      val mini = range == 1 || bombType == BombType.Firecracker || bombType == BombType.Fungus ||
        bombType == BombType.Pyro
      bomb.sprite = display.createBomb(mini, x * BlockWidth, y * BlockHeight, bomb.anime)
    true

  // ---- bombs and players ----

  /** StunPlayers: a moving bomb stuns the players it touches. */
  private[sim] def stunPlayers(): Unit =
    val players = game.players
    var bomb = exploList
    while bomb != null do
      if bomb.dir != Dir.Stop then
        var clickFlags = 0
        var p = 0
        while p < players.length do
          val ps = players(p)
          if ps.invincible == 0 && ps.morphed == 0 && ps.daleifing == 0 &&
            abs(bomb.x * BlockWidth + bomb.dx - ps.x) < BombStunX &&
            abs(bomb.y * BlockHeight + bomb.dy - ps.y - BlockHeight) < BombStunY
          then clickFlags |= 1 << p
          p += 1
        if clickFlags != 0 then
          p = 0
          while p < players.length do
            if (clickFlags & (1 << p)) != 0 && players(p).stunned == 0 then
              players(p).stunned = PlayerConst.StunTime
              display.play(Sound.Stun, Sound.position(players(p).x))
            p += 1
          doPlayerClick(bomb)
      bomb = bomb.next

  /** MoveBomb: a bomb at rest starts to move (kick, snooker, morphed player). */
  def moveBomb(x: Int, y: Int, dir: Int): Unit =
    val bomb = bombAt(x, y)
    if bomb != null && bomb.dir == Dir.Stop then
      bomb.dir = dir
      dir match
        case Dir.Up | Dir.Down    => bomb.dx = 0
        case Dir.Left | Dir.Right => bomb.dy = 0
        case _                    => ()

  /** CheckDistribExpl: no extra is put back on a square in the flames. */
  private[sim] def checkDistribExpl(distExtra: Array[Int], freeBlocks0: Int): Int =
    var freeBlocks = freeBlocks0
    var bomb = exploList
    while bomb != null do
      if bomb.count >= 0 then
        val ra = math.min(bomb.range, bomb.count + 1)
        // a bomb that jumped out of the map has a row outside the table: like in the oracle,
        // nothing is there
        def clear(x: Int, y: Int): Unit =
          if y >= 0 && y < MazeH then
            if (distExtra(y) & (1 << x)) != 0 then freeBlocks -= 1
            distExtra(y) &= ~(1 << x)
        var x = bomb.x
        while x <= bomb.x + ra && x < MazeW do
          clear(x, bomb.y)
          x += 1
        x = bomb.x
        while x >= bomb.x - ra && x >= 0 do
          clear(x, bomb.y)
          x -= 1
        var y = bomb.y
        while y <= bomb.y + ra && y < MazeH do
          clear(bomb.x, y)
          y += 1
        y = bomb.y
        while y >= bomb.y - ra && y >= 0 do
          clear(bomb.x, y)
          y -= 1
      bomb = bomb.next
    freeBlocks

  /** The bombs at rest that are less than two squares from a player, with their distance. */
  private def bombsNear(ps: Player)(action: (Bomb, Int, Int) => Unit): Unit =
    var bomb = exploList
    while bomb != null do
      if bomb.dir == Dir.Stop then
        val ex = bomb.x * BlockWidth - ps.x
        val ey = (bomb.y - 1) * BlockHeight - ps.y
        if abs(ex) < 2 * BlockWidth && abs(ey) < 2 * BlockHeight && (ex != 0 || ey != 0) then
          action(bomb, ex, ey)
      bomb = bomb.next

  /** DoAir: the air pump blows the bombs away. */
  def doAir(ps: Player): Unit =
    bombsNear(ps) { (bomb, ex, ey) =>
      if abs(ex) * BlockHeight >= abs(ey) * BlockWidth then
        if ex < 0 then
          bomb.dir = Dir.Left
          if map.checkMaze(bomb.x - 1, bomb.y) then
            if ey < 0 then bomb.dir = Dir.Up else if ey > 0 then bomb.dir = Dir.Down
        else
          bomb.dir = Dir.Right
          if map.checkMaze(bomb.x + 1, bomb.y) then
            if ey < 0 then bomb.dir = Dir.Up else if ey > 0 then bomb.dir = Dir.Down
      else if ey < 0 then bomb.dir = Dir.Up
      else bomb.dir = Dir.Down
    }

  /** DoSuck: the sucker pulls the bombs. */
  def doSuck(ps: Player): Unit =
    bombsNear(ps) { (bomb, ex, ey) =>
      if abs(ex) * BlockHeight >= abs(ey) * BlockWidth then
        bomb.dir = if ex < 0 then Dir.Right else Dir.Left
      else bomb.dir = if ey < 0 then Dir.Down else Dir.Up
    }

  /** DoJump: the bombs jump away. */
  def doJump(ps: Player): Unit =
    bombsNear(ps) { (bomb, ex, ey) =>
      bomb.jump = 7 * ps.jumpButton
      if abs(ex) * BlockHeight >= abs(ey) * BlockWidth then
        bomb.dir = if ex < 0 then Dir.Left else Dir.Right
      else bomb.dir = if ey < 0 then Dir.Up else Dir.Down
    }

  /** DoNastyWalls: the walls of some levels throw bombs. */
  private[sim] def doNastyWalls(gameTime: Int): Unit =
    if gameTime >= nextNasty then
      if gameTime >= nextNasty + NastyInc then nextNasty += NastyInc * 2
      if rng.number(level.gentleNasty) < gameTime then
        var x = 0
        var y = 0
        var dir = Dir.Stop
        if level.ceilNasty != 0 then
          x = rng.number(MazeW - 2) + 1
          rng.number(MazeH - 2)
          dir = Dir.Down
          y = 1
        else
          dir = Dir.Up + rng.number(4)
          dir match
            case Dir.Up =>
              x = rng.number(MazeW - 2) + 1
              y = MazeH - 2
            case Dir.Left =>
              x = MazeW - 2
              y = rng.number(MazeH - 2) + 1
            case Dir.Down =>
              x = rng.number(MazeW - 2) + 1
              y = 1
            case _ =>
              x = 1
              y = rng.number(MazeH - 2) + 1
        newExplosion(null, x, y, level.rangeNasty, false, false, BombType.Close, 0, dir)

  /** The state, as the oracle writes it. */
  private[sim] def dump(out: StateBuffer): Unit =
    out.put(slowMotionBurst)
    out.put(nextNasty)
    out.put(level.ceilNasty)
    out.put(curBombTime)
    out.put(numExpl)
    var n = 0
    var bomb = exploList
    while bomb != null do
      n += 1
      bomb = bomb.next
    out.put(n)
    bomb = exploList
    while bomb != null do
      bomb.dump(out)
      bomb = bomb.next
