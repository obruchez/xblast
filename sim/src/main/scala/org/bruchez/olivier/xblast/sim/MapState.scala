// From map.c of XBlast TNT 2.10.4, (C) by Oliver Vogel and the XBlast TNT team.
// GPL-2.0-or-later.
package org.bruchez.olivier.xblast.sim

import Geom.*

/** The squares of the level: walls, extras and explosions. */
final class MapState(game: Game):

  // The memory of the map. The original never checks x and y, and it reads and writes around
  // its tables: an explosion at the edge of the map looks at the squares next to it. So the
  // tables are one block, like in the oracle (oracle/src/w_map.c): zeros, the maze (which has
  // one more column and one more row than the level), the extras, zeros.
  private val MazeSize = (MazeW + 1) * (MazeH + 1)
  private val ExtraSize = MazeW * MazeH
  private val MazeBase = MapState.Guard
  private val ExtraBase = MazeBase + MazeSize
  //
  // The original keeps this memory from one level to the next. A new level sets the squares
  // of its map one after the other; a bomb that the map puts on a square looks at the squares
  // next to it, and those that are not set yet still hold the map of the level before. What
  // the game wrote around the map stays too.
  private val before: Option[MapState] = game.previous.map(_.map)
  private val mem: Array[Int] = before match
    case Some(map) => map.mem.clone()
    case None      => new Array[Int](MapState.Guard + MazeSize + ExtraSize + MapState.Guard)

  private var explMaze: Array[Int] = new Array[Int](MazeW * MazeH)
  private var oldExplMaze: Array[Int] = new Array[Int](MazeW * MazeH)
  // the original draws the map before the first frame, and this clears the two flags
  private var explDirty = 0
  private var explOldDirty = 0

  private val extraProb = game.level.extraProb
  private val distribExtras = game.level.distribExtras

  // further away than the zeros of the oracle: nothing to read, nothing to write
  private def read(i: Int): Int = if i >= 0 && i < mem.length then mem(i) else 0
  private def write(i: Int, value: Int): Unit = if i >= 0 && i < mem.length then mem(i) = value

  /** maze[x][y] of the original */
  private def mazeAt(x: Int, y: Int): Int = read(MazeBase + x * (MazeH + 1) + y)
  private def mazeSet(x: Int, y: Int, value: Int): Unit =
    write(MazeBase + x * (MazeH + 1) + y, value)

  /** extra[x][y] of the original */
  private def extraAt(x: Int, y: Int): Int = read(ExtraBase + x * MazeH + y)
  private def extraSet(x: Int, y: Int, value: Int): Unit = write(ExtraBase + x * MazeH + y, value)

  /** GetMazeBlock */
  def block(x: Int, y: Int): Int = mazeAt(x, y)

  /** GetBlockExtra */
  def blockExtra(x: Int, y: Int): Int = extraAt(x, y)

  /** SetBlockExtra */
  def setBlockExtra(x: Int, y: Int, value: Int): Unit = extraSet(x, y, value)

  /** CheckMaze: something a player cannot walk on. */
  def checkMaze(x: Int, y: Int): Boolean =
    val t = mazeAt(x, y)
    t == Tile.Block || t == Tile.BlockRise || t == Tile.Extra || t == Tile.ExtraOpen ||
    t == Tile.Void || t < 0

  /** CheckMazeFree */
  def checkMazeFree(x: Int, y: Int): Boolean =
    val t = mazeAt(x, y)
    t == Tile.Free || t == Tile.Burned

  /** CheckMazeFree2 */
  def checkMazeFree2(x: Int, y: Int): Boolean =
    val t = mazeAt(x, y)
    t == Tile.Free || t == Tile.Void || t == Tile.Burned

  /** CheckMazeWall */
  def checkMazeWall(x: Int, y: Int): Boolean =
    val t = mazeAt(x, y)
    t == Tile.Block || t == Tile.BlockRise

  /** CheckMazePhantomWall */
  def checkMazePhantomWall(x: Int, y: Int): Boolean =
    val t = mazeAt(x, y)
    t == Tile.Block || t == Tile.BlockRise || t == Tile.Void

  /** CheckMazeGhost. The limits on x and y are swapped in the original. */
  def checkMazeGhost(ghost: Int, x: Int, y: Int): Boolean =
    if ghost == 0 then checkMaze(x, y)
    else
      val t = mazeAt(x, y)
      t == Tile.Void || t < 0 || x <= 0 || y <= 0 || x > MazeH || y > MazeW - 4

  /** CheckMazeSolid */
  def checkMazeSolid(x: Int, y: Int): Boolean =
    val t = mazeAt(x, y)
    t == Tile.Block || t == Tile.BlockRise || t == Tile.Extra || t == Tile.ExtraOpen

  /** CheckMazeOpen */
  def checkMazeOpen(x: Int, y: Int): Boolean =
    val t = mazeAt(x, y)
    t == Tile.Free || t == Tile.Burned || t == Tile.Void

  /** CheckMazeExtra */
  def checkMazeExtra(x: Int, y: Int): Boolean = mazeAt(x, y) == Tile.Extra

  /** CheckExplosion. Around the table of the explosions are zeros. */
  def checkExplosion(x: Int, y: Int): Boolean =
    val i = x * MazeH + y
    i >= 0 && i < explMaze.length && explMaze(i) != 0

  /** The flames on the square, as the original keeps them: 0x10 when it burns, and the picture of
    * the flame in the low four bits.
    */
  private[sim] def explosion(x: Int, y: Int): Int = explMaze(x * MazeH + y)

  /** SetExplBlock */
  def setExplBlock(x: Int, y: Int, value: Int): Unit =
    if x >= 0 && y >= 0 && x < MazeW && y < MazeH then
      explMaze(x * MazeH + y) |= value
      explDirty |= 1 << y

  /** SetMazeBlock */
  def setMazeBlock(x: Int, y: Int, block: Int): Unit =
    block match
      case Tile.Extra =>
        // what is under a block that can be blown up
        val rnd = game.rng.number(64)
        extraSet(
          x,
          y,
          if rnd < extraProb(0) then Tile.Bomb
          else if rnd < extraProb(1) then Tile.Range
          else if rnd < extraProb(2) then Tile.Sick
          else if rnd < extraProb(3) then Tile.Special
          else if rnd < extraProb(4) then Tile.Evil
          else Tile.Free
        )
        mazeSet(x, y, block)
      case Tile.Evil =>
        // a hidden bomb
        mazeSet(x, y, Tile.Free)
        extraSet(x, y, Tile.Free)
        game.bombs.newEvilBomb(x, y)
      case Tile.ExtraOpen =>
        mazeSet(x, y, block)
      case _ =>
        mazeSet(x, y, block)
        extraSet(x, y, Tile.Free)

  /** GetExtra: the extra a player picks up on a square, or 0. */
  def getExtra(invincible: Int, x: Int, y: Int): Int =
    val tile = mazeAt(x, y)
    var extraBlock = if tile <= Tile.ExtraOpen then 0 else tile
    if invincible > 0 && extraBlock == Tile.Sick then extraBlock = 0
    if extraBlock != 0 && tile != Tile.Void then setMazeBlock(x, y, Tile.Free)
    if extraBlock == Tile.Special &&
      (distribExtras == ExtraDistribution.Get || distribExtras == ExtraDistribution.Double)
    then distributeExtras(0, 0, -1, 0)
    extraBlock

  /** DistribSpecial */
  def distribSpecial: Boolean = distribExtras == ExtraDistribution.Special

  /** PutExtras */
  private def putExtras(freeBlocks0: Int, distPos: Array[Int], tile: Int, numExtras: Int): Int =
    var freeBlocks = freeBlocks0
    var i = 0
    while freeBlocks > 0 && i < numExtras do
      val where = game.rng.number(freeBlocks)
      setMazeBlock(distPos(where) / MazeH, distPos(where) % MazeH, tile)
      freeBlocks -= 1
      if where != freeBlocks then
        val swap = distPos(where)
        distPos(where) = distPos(freeBlocks)
        distPos(freeBlocks) = swap
      i += 1
    freeBlocks

  /** DistributeExtras: puts the extras of a dead player back on free squares. */
  def distributeExtras(bombs: Int, range: Int, extras: Int, specials: Int): Unit =
    if bombs + range + extras + specials == 0 then return
    val distExtra = new Array[Int](MazeH)
    var freeBlocks = 0
    var x = 0
    while x < MazeW do
      var y = 0
      while y < MazeH do
        val t = mazeAt(x, y)
        if t == Tile.Burned || t == Tile.Free then
          distExtra(y) |= 1 << x
          freeBlocks += 1
        y += 1
      x += 1
    freeBlocks = game.bombs.checkDistribExpl(distExtra, freeBlocks)
    if freeBlocks <= 0 then return
    // positions as x * MazeH + y, in the order of the original
    val distPos = new Array[Int](MazeW * MazeH)
    var i = 0
    x = 0
    while x < MazeW do
      var y = 0
      while y < MazeH do
        if (distExtra(y) & (1 << x)) != 0 then
          distPos(i) = x * MazeH + y
          i += 1
        y += 1
      x += 1
    val numExtras = distribExtras match
      case ExtraDistribution.Single  => if extras > 0 then 1 else 0
      case ExtraDistribution.All     => if extras > 0 then extras else 0
      case ExtraDistribution.Special => (specials + 2) / 3
      case ExtraDistribution.Get     => if extras < 0 then 1 else 0
      case ExtraDistribution.Double  => if extras < 0 then 2 else 0
      case _                         => 0
    freeBlocks = putExtras(freeBlocks, distPos, Tile.Special, numExtras)
    if freeBlocks <= 0 then return
    freeBlocks = putExtras(freeBlocks, distPos, Tile.Range, range)
    if freeBlocks <= 0 then return
    putExtras(freeBlocks, distPos, Tile.Bomb, bombs)

  /** BlastExtraBlock: what an explosion does to the square where it stops. */
  def blastExtraBlock(x: Int, y: Int): Unit =
    mazeAt(x, y) match
      case Tile.ExtraOpen => setMazeBlock(x, y, extraAt(x, y))
      case Tile.Special   =>
        if distribExtras == ExtraDistribution.Get || distribExtras == ExtraDistribution.Double
        then distributeExtras(0, 0, -1, 0)
        setMazeBlock(x, y, Tile.Free)
      case Tile.Sick | Tile.Bomb | Tile.Range => setMazeBlock(x, y, Tile.Free)
      case _                                  => ()

  /** ClearRedrawMap: the end of a frame. The explosions of the frame become the old ones. */
  private[sim] def clearRedrawMap(): Unit =
    val swap = oldExplMaze
    oldExplMaze = explMaze
    explMaze = swap
    explOldDirty = explDirty
    explDirty = 0
    java.util.Arrays.fill(explMaze, 0)

  /** ConfigLevelMap */
  private[sim] def configLevel(): Unit =
    var y = 0
    while y < MazeH do
      val row = game.level.rows(y)
      var x = 0
      while x < MazeW do
        setMazeBlock(x, y, LevelConfig.tileOfChar(row.charAt(x)))
        explMaze(x * MazeH + y) = 0
        oldExplMaze(x * MazeH + y) = 0
        x += 1
      y += 1

  /** The state, as the oracle writes it. */
  private[sim] def dump(out: StateBuffer): Unit =
    var i = MazeBase
    while i < ExtraBase + ExtraSize do
      out.put(mem(i))
      i += 1
    explMaze.foreach(out.put)
    oldExplMaze.foreach(out.put)
    out.put(explDirty)
    out.put(explOldDirty)
    out.put(distribExtras)

object MapState:
  /** How many zeros are before and after each table of the map (ORACLE_GUARD of the oracle). */
  val Guard = 1024
