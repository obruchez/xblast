// From map.c of XBlast TNT 2.10.4, (C) by Oliver Vogel and the XBlast TNT team.
// GPL-2.0-or-later.
package org.bruchez.olivier.xblast.sim

import Geom.*

/** The squares of the level: walls, extras and explosions. */
final class MapState(game: Game):

  // the original has one more column and one more row than the level; they stay free
  private val maze = new Array[Int]((MazeW + 1) * (MazeH + 1))
  private val extra = new Array[Int](MazeW * MazeH)
  private val explMaze = new Array[Int](MazeW * MazeH)
  private val oldExplMaze = new Array[Int](MazeW * MazeH)
  private val explDirty = 0
  private val explOldDirty = 0

  private val extraProb = game.level.extraProb

  /** maze[x][y] of the original. Around the level, the original reads the memory next to the
    * square: the next column, or the spare row. Before the first square it reads memory that we do
    * not know; we say it is free.
    */
  private def mazeAt(x: Int, y: Int): Int =
    val i = x * (MazeH + 1) + y
    if i < 0 || i >= maze.length then Tile.Free else maze(i)

  /** GetMazeBlock without the checks of the display. */
  def block(x: Int, y: Int): Int = mazeAt(x, y)

  /** GetBlockExtra */
  def blockExtra(x: Int, y: Int): Int = extra(x * MazeH + y)

  /** CheckMazeFree */
  def checkMazeFree(x: Int, y: Int): Boolean =
    val tile = mazeAt(x, y)
    tile == Tile.Free || tile == Tile.Burned

  /** SetMazeBlock */
  def setMazeBlock(x: Int, y: Int, block: Int): Unit =
    val m = x * (MazeH + 1) + y
    val e = x * MazeH + y
    block match
      case Tile.Extra =>
        // what is under a block that can be blown up
        val rnd = game.rng.number(64)
        extra(e) =
          if rnd < extraProb(0) then Tile.Bomb
          else if rnd < extraProb(1) then Tile.Range
          else if rnd < extraProb(2) then Tile.Sick
          else if rnd < extraProb(3) then Tile.Special
          else if rnd < extraProb(4) then Tile.Evil
          else Tile.Free
        maze(m) = block
      case Tile.Evil =>
        // a hidden bomb
        maze(m) = Tile.Free
        extra(e) = Tile.Free
        game.bombs.newEvilBomb(x, y)
      case Tile.ExtraOpen =>
        maze(m) = block
      case _ =>
        maze(m) = block
        extra(e) = Tile.Free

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
    maze.foreach(out.put)
    extra.foreach(out.put)
    explMaze.foreach(out.put)
    oldExplMaze.foreach(out.put)
    out.put(explDirty)
    out.put(explOldDirty)
    out.put(game.level.distribExtras)
