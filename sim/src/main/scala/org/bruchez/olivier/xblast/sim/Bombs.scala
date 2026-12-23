// From bomb.h and bomb.c of XBlast TNT 2.10.4, (C) by Oliver Vogel and the XBlast TNT team.
// GPL-2.0-or-later.
package org.bruchez.olivier.xblast.sim

import scala.collection.mutable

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

  private val level = game.level

  /** the bombs, oldest first (exploList) */
  private val list = mutable.ArrayBuffer.empty[Bomb]
  private val bombMaze = new Array[Bomb | Null](MazeW * MazeH)
  private var numExpl = 0

  private val initialBombDir = level.initialBombDir
  private val curBombTime = level.fuseTime
  private val nextNasty = level.nextNasty
  private val ceilNasty = level.ceilNasty

  /** NewEvilBomb: a hidden bomb of the level. */
  def newEvilBomb(x: Int, y: Int): Boolean =
    newExplosion(null, x, y, 3, false, false, BombType.Evil, 0, Dir.Default)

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
    if bombMaze(x * MazeH + y) != null then return false
    val bomb = new Bomb
    bombMaze(x * MazeH + y) = bomb
    numExpl += 1
    list += bomb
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
      case BombType.Default => level.defaultBomb
      case BombType.Special => level.specialBomb
      case BombType.Evil    => level.evilBomb
      case other            => other
    bomb.bombType = bombType
    if bombType == BombType.Random then
      bomb.bombType = game.rng.number(5) match
        case 0 => BombType.Napalm
        case 1 => BombType.Firecracker
        case 2 => BombType.Grenade
        case 3 => BombType.Fungus
        case _ => BombType.Pyro
    bomb.typeExtr = typeExtr
    // a bomb that moves from the start
    if bombType != BombType.Close then
      bomb.dir match
        case Dir.Down  => if game.map.checkMazeFree(x, y + 1) then bomb.dy = BombTime.BombVy
        case Dir.Up    => if game.map.checkMazeFree(x, y - 1) then bomb.dy = -BombTime.BombVy
        case Dir.Left  => if game.map.checkMazeFree(x - 1, y) then bomb.dx = -BombTime.BombVx
        case Dir.Right => if game.map.checkMazeFree(x + 1, y) then bomb.dx = BombTime.BombVx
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
      bomb.anime = BombTime.MaxBombAnime - 2
      bomb.nextAnime = 1
    else if bombType == BombType.Short then
      bomb.count = -curBombTime / 4
      bomb.anime = 3 * BombTime.MaxBombAnime / 4
      bomb.nextAnime = 1 + curBombTime / (BombTime.MaxBombAnime - 1) - curBombTime / 4
    else if bomb.isSniping != 0 then bomb.count = -GameTime
    else
      bomb.count = -curBombTime
      bomb.anime = 0
      bomb.nextAnime = 1 + curBombTime / (BombTime.MaxBombAnime - 1) - curBombTime
    bomb.blink = BombTime.Normal >> 1
    true

  /** The state, as the oracle writes it. */
  private[sim] def dump(out: StateBuffer): Unit =
    out.put(level.slowMotionBurst)
    out.put(nextNasty)
    out.put(ceilNasty)
    out.put(curBombTime)
    out.put(numExpl)
    out.put(list.length)
    list.foreach(_.dump(out))
