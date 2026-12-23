// From player.c of XBlast TNT 2.10.4, (C) by Oliver Vogel and the XBlast TNT team.
// GPL-2.0-or-later.
package org.bruchez.olivier.xblast.sim

import Geom.*
import PlayerConst.*
import PlayerLogic.*

/** What the players do each frame: walking, illnesses, dying and coming back. */
final class PlayerLogic(game: Game):

  private val level = game.level
  private val players = game.players
  private val numPlayer = players.length
  private def map = game.map
  private def bombs = game.bombs
  private def rng = game.rng
  private val display = game.display

  private def sprite(ps: Player): Sprite = display.playerSprites(ps.index)
  private def play(sound: Int, ps: Player): Unit = display.play(sound, Sound.position(ps.x))

  /** The message that shows the bomb type a player chose. */
  private[sim] def showChoice(ps: Player): Unit =
    display.setMessage(
      s"${display.names(ps.index)} : ${BombType.choiceNames(ps.choiceBombType)}",
      perm = true
    )

  private def abs(v: Int): Int = if v < 0 then -v else v
  private def flag(b: Boolean): Int = if b then 1 else 0

  /** The most steps a player makes in one frame. The original has no limit, and it can freeze: with
    * the extra "speed2", each extra adds one step; when the level puts a new extra on the map each
    * time a player takes one, and the only free square is under the player, each step gives one
    * more step. The original then counts up to two billions. No player gets near 1000 steps another
    * way.
    */
  private val MaxSteps = 1000

  /** MAX_JUNKIE_TIME: the original draws a random number each time it uses it. */
  private def maxJunkieTime(): Int = 384 + rng.number(31)

  /** The first bomb type with a name, from a start type. */
  private[sim] def choiceBombFrom(start: Int): Int =
    var h = start
    while !BombType.hasChoiceName(h) do h = (h + 1) % BombType.Count
    h

  /** DropBomb */
  def dropBomb(ps: Player, bombType0: Int): Unit =
    if ps.bombs != 0 && ps.sniping != 1 && ps.illness != Health.IllEmpty && ps.morphed < 2 &&
      (bombType0 == BombType.Default || ps.specialBombs > 0 ||
        ps.choiceBombType != BombType.Count) && ps.lives > 0
    then
      val bombType = if ps.choiceBombType != BombType.Count then ps.choiceBombType else bombType0
      if bombs.newPlayerBomb(ps, bombType) then
        play(Sound.Drop, ps)
        ps.bombs -= 1
        if ps.morphed != 0 then
          ps.morphed = 2
          ps.numMorph -= 1
        if ps.sniping != 0 then ps.numSnipe -= 1
        if bombType != BombType.Default && ps.choiceBombType == BombType.Count then
          ps.specialBombs -= 1
      else if ps.morphed != 0 then ps.morphed = 0

  /** True when the player cannot go on to the square (x, y). */
  private def blocked(ps: Player, atSquare: Boolean, x: Int, y: Int, inside: Boolean): Boolean =
    !(!(atSquare && map.checkMazeGhost(ps.ghost, x, y)) ||
      (!(if ps.phantom != 0 then map.checkMazePhantomWall(x, y) else map.checkMaze(x, y)) &&
        inside))

  /** The kick: the bomb goes away, or comes back with the "daleif" illness. */
  private def kick(ps: Player, x: Int, y: Int, away: Int, back: Int): Unit =
    if ps.kick != 0 then
      play(Sound.Kick, ps)
      (ps.daleif & rng.number(2)) match
        case 0 => bombs.moveBomb(x, y, away)
        case _ =>
          ps.daleifing = DaleifTime
          bombs.moveBomb(x, y, back)
      ps.dSoll = Dir.Stop

  /** The picture of a player who walks or stops: the illnesses "reverse" and "reverse2" show the
    * player in another direction.
    */
  private def walkAnime(ps: Player, normal: Int, reverse2: Int, reverse: Int, step: Int): Unit =
    val base =
      if ps.illness == Health.IllReverse then reverse
      else if ps.illness == Health.IllReverse2 then reverse2
      else normal
    sprite(ps).anime = base + step % 4

  /** WalkStop */
  private def walkStop(ps: Player): Unit =
    ps.dLook match
      case Dir.Down  => walkAnime(ps, Anime.StopDown, Anime.StopLeft, Anime.StopUp, 0)
      case Dir.Up    => walkAnime(ps, Anime.StopUp, Anime.StopRight, Anime.StopDown, 0)
      case Dir.Left  => walkAnime(ps, Anime.StopLeft, Anime.StopDown, Anime.StopRight, 0)
      case Dir.Right => walkAnime(ps, Anime.StopRight, Anime.StopUp, Anime.StopLeft, 0)
      case _         => ()

  private def walkUp(ps: Player, atSquare: Boolean, mazex: Int, mazey0: Int): Unit =
    var mazey = mazey0
    if !blocked(ps, atSquare, mazex, mazey - 1, mazey > 1) then
      ps.y -= StepVert
      if ps.y < 0 then ps.y = PixH - BlockHeight * 2
      mazey = ps.y / BlockHeight + 1
      walkAnime(ps, Anime.WalkUp0, Anime.WalkLeft0, Anime.WalkDown0, ps.y / StepVert)
    else
      ps.dIst = Dir.Stop
      walkAnime(ps, Anime.StopUp, Anime.StopLeft, Anime.StopDown, 0)
    if bombs.checkBomb(mazex, mazey) && ps.y % BlockHeight == StepVert * BombStep &&
      ps.through == 0
    then
      kick(ps, mazex, mazey, Dir.Up, Dir.Down)
      ps.y += StepVert
      ps.y = (ps.y + PixH) % PixH

  private def walkLeft(ps: Player, atSquare: Boolean, mazex0: Int, mazey: Int): Unit =
    var mazex = mazex0
    if !blocked(ps, atSquare, mazex - 1, mazey, mazex > 1) then
      ps.x -= StepHori
      if ps.x < 0 then ps.x = PixW
      mazex = ps.x / BlockWidth
      // with the "reverse2" illness the original divides by the vertical step here
      if ps.illness == Health.IllReverse2 then
        sprite(ps).anime = Anime.WalkDown0 + (ps.x / StepVert) % 4
      else walkAnime(ps, Anime.WalkLeft0, Anime.WalkDown0, Anime.WalkRight0, ps.x / StepHori)
    else
      ps.dIst = Dir.Stop
      walkAnime(ps, Anime.StopLeft, Anime.StopDown, Anime.StopRight, 0)
    if bombs.checkBomb(mazex, mazey) && ps.x % BlockWidth == StepHori * BombStep &&
      ps.through == 0
    then
      kick(ps, mazex, mazey, Dir.Left, Dir.Right)
      ps.x += StepHori

  private def walkDown(ps: Player, atSquare: Boolean, mazex: Int, mazey0: Int): Unit =
    var mazey = mazey0
    if !blocked(ps, atSquare, mazex, mazey + 1, mazey < MazeH - 2) then
      ps.y += StepVert
      if ps.y >= PixH - BlockHeight * 2 then ps.y = 0
      mazey = ps.y / BlockHeight + 1
      walkAnime(ps, Anime.WalkDown0, Anime.WalkRight0, Anime.WalkUp0, ps.y / StepVert)
    else
      ps.dIst = Dir.Stop
      walkAnime(ps, Anime.StopDown, Anime.StopRight, Anime.StopUp, 0)
    if bombs.checkBomb(mazex, mazey + 1) &&
      ps.y % BlockHeight == BlockHeight - StepVert * BombStep && ps.through == 0
    then
      kick(ps, mazex, mazey + 1, Dir.Down, Dir.Up)
      ps.y -= StepVert

  private def walkRight(ps: Player, atSquare: Boolean, mazex0: Int, mazey: Int): Unit =
    var mazex = mazex0
    if !blocked(ps, atSquare, mazex + 1, mazey, mazex < MazeW - 2) then
      ps.x += StepHori
      if ps.x >= PixW - BlockWidth then ps.x = 0
      mazex = ps.x / BlockWidth
      if ps.illness == Health.IllReverse2 then
        sprite(ps).anime = Anime.WalkUp0 + (ps.x / StepVert) % 4
      else walkAnime(ps, Anime.WalkRight0, Anime.WalkUp0, Anime.WalkLeft0, ps.x / StepHori)
    else
      ps.dIst = Dir.Stop
      walkAnime(ps, Anime.StopRight, Anime.StopUp, Anime.StopLeft, 0)
    if bombs.checkBomb(mazex + 1, mazey) &&
      ps.x % BlockWidth == BlockWidth - StepHori * BombStep && ps.through == 0
    then
      kick(ps, mazex + 1, mazey, Dir.Right, Dir.Left)
      ps.x -= StepHori

  /** TeleportPlayer: to a random square without a wall. */
  private def teleportPlayer(ps: Player, mazeX: Int, mazeY: Int): Boolean =
    val fs = new Array[Int](MazeW * MazeH)
    var n = 0
    var i = 0
    while i < MazeW do
      var j = 0
      while j < MazeH do
        if !map.checkMaze(i, j) then
          fs(n) = i + j * MazeW
          n += 1
        j += 1
      i += 1
    if n > 0 then
      val k = fs(rng.number(n))
      val newX = k % MazeW
      val newY = k / MazeW
      val free =
        if ps.phantom != 0 then !map.checkMazePhantomWall(newX, newY)
        else !map.checkMaze(newX, newY)
      if free && (mazeX != newX || mazeY != newY) then
        play(Sound.Tele1, ps)
        ps.x = newX * BlockWidth
        ps.y = (newY - 1) * BlockHeight
        ps.dSoll = Dir.Stop
        ps.dLook = Dir.Down
        play(Sound.Tele2, ps)
        return true
    false

  /** DoWalk: one frame of a player who is alive and free to move. */
  private def doWalk(ps: Player, gameTime: Int): Unit =
    if ps.illness != Health.IllSlow || gameTime % 2 == 0 then
      var i = 0
      // a running player makes several steps; the illness and the speed can change during the
      // loop. MaxSteps is not in the original, see its comment
      while i < MaxSteps &&
        i <= flag(ps.illness == Health.IllRun) * (if ps.speed == 0 then 1 else ps.speed)
      do
        var atSquare = false
        val mazeX = ps.x / BlockWidth
        val mazeY = ps.y / BlockHeight + 1
        if ps.x % BlockWidth == 0 && ps.y % BlockHeight == 0 then
          atSquare = true
          if ps.teleport == TeleportTime && teleportPlayer(ps, mazeX, mazeY) then ps.teleport -= 1
          ps.dIst = ps.dSoll
          if ps.dIst != Dir.Stop then ps.dLook = ps.dIst
        if ps.illness == Health.IllTeleport && rng.number(32) == 0 then
          teleportPlayer(ps, mazeX, mazeY)
          ps.dIst = Dir.Stop
          ps.dSoll = Dir.Stop
        if ps.sniping != 1 then
          ps.dIst match
            case Dir.Left  => walkLeft(ps, atSquare, mazeX, mazeY)
            case Dir.Right => walkRight(ps, atSquare, mazeX, mazeY)
            case Dir.Down  => walkDown(ps, atSquare, mazeX, mazeY)
            case Dir.Up    => walkUp(ps, atSquare, mazeX, mazeY)
            case Dir.Stop  => walkStop(ps)
            case _         => ()
        display.move(sprite(ps), ps.x, ps.y)
        // an extra on the square
        if ps.x % BlockWidth == 0 && ps.y % BlockHeight == 0 then
          map.getExtra(ps.invincible, ps.x / BlockWidth, ps.y / BlockHeight + 1) match
            case Tile.Bomb =>
              play(Sound.NewBomb, ps)
              ps.bombs += 1
            case Tile.Range =>
              play(Sound.MoreFire, ps)
              if ps.range < MaxRange then ps.range += 1
            case Tile.Sick =>
              ps.illtime = IllTime
              ps.illness = rng.number(MaxIll) + 1
              play(if ps.illness == Health.IllInvisible then Sound.Invis else Sound.Bad, ps)
              if ps.illness == Health.IllReverse then
                ps.dIst = ps.dIst match
                  case Dir.Down  => Dir.Up
                  case Dir.Up    => Dir.Down
                  case Dir.Left  => Dir.Right
                  case Dir.Right => Dir.Left
                  case other     => other
              if ps.illness == Health.IllReverse2 then
                ps.dIst = ps.dIst match
                  case Dir.Down  => Dir.Left
                  case Dir.Up    => Dir.Right
                  case Dir.Left  => Dir.Up
                  case Dir.Right => Dir.Down
                  case other     => other
            case Tile.Special =>
              ps.numExtras += 1
              game.specials.extra(ps)
            case _ => ()
        i += 1
    if ps.phantom > 0 then ps.phantom -= 1
    if ps.through != 0 then ps.through -= 1
    if ps.ghost != 0 then
      ps.ghost -= 1
      // a ghost who stops being one inside a wall dies
      if ps.ghost == 0 && ps.lives > 0 &&
        map.checkMaze(ps.x / BlockWidth, ps.y / BlockHeight + 1)
      then
        ps.lives = 1
        ps.dying = DeadTime
    if ps.laola != 0 then
      sprite(ps).anime = LaolaAnime(ps.laola - 1)
      ps.laola -= 1
    else if ps.looser != 0 then
      sprite(ps).anime = LooserAnime(ps.looser - 1)
      ps.looser -= 1
    if ps.invincible > 0 then ps.invincible -= 1
    else if ps.teleport > 1 then ps.teleport -= 1
    // shown, hidden or blinking
    var mode = Sprite.Unmapped
    if ps.inActive == 0 && ps.illness != Health.IllInvisible then
      mode = Sprite.Mapped
      if ps.cloaking < 0 then
        ps.cloaking += 1
        mode = if (ps.cloaking & 1) != 0 then ps.disp else Sprite.Unmapped
      if ps.ghost < 64 && ps.ghost != 0 && (ps.ghost & 1) != 0 then mode |= Sprite.Masked
      if ps.invincible > 0 then
        if (ps.invincible & 1) != 0 then mode |= Sprite.Masked
      else if ps.teleport > 1 && ((ps.teleport >> 1) & 1) != 0 then mode |= Sprite.Masked
    sprite(ps).mode = mode
    if ps.illness != ps.health then
      val time = ps.illtime
      ps.illtime -= 1
      if time == 0 then ps.illness = ps.health
    if ps.x % BlockWidth == 0 && ps.y % BlockHeight == 0 && ps.illness == Health.IllBomb &&
      rng.number(4) != 0
    then
      dropBomb(
        ps,
        if ps.choiceBombType != BombType.Count then ps.choiceBombType else BombType.Default
      )

  /** DoMorph: a player who is a bomb steers it. */
  private def doMorph(ps: Player): Unit =
    sprite(ps).anime = Anime.Morphed
    sprite(ps).mode = if ps.morphed == 2 then Sprite.Mapped else Sprite.Unmapped
    if ps.dSoll != Dir.Stop then
      bombs.moveBomb(ps.x / BlockWidth, ps.y / BlockHeight + 1, ps.dSoll)
      ps.dSoll = Dir.Stop

  /** DoJunkie */
  private[sim] def doJunkie(): Unit =
    var p = 0
    while p < numPlayer do
      val ps = players(p)
      if ps.lives != 0 && ps.junkie != 0 then
        ps.junkie -= 1
        ps.junkie match
          case JunkieTime1 | JunkieTime2 =>
            ps.illtime = JunkieIllTime
            ps.illness = rng.number(MaxIll) + 1
          case JunkieTime3 =>
            ps.stunned += JunkieStunTime
            ps.illtime = JunkieIllTime
            ps.illness = Health.IllRun
          case 0 =>
            ps.dying = DeadTime
            ps.junkie = maxJunkieTime()
          case _ => ()
      p += 1

  /** ElectrifyOtherPlayers */
  def electrifyOtherPlayers(nplayer: Int): Boolean =
    var count = 0
    var p = 0
    while p < numPlayer do
      val other = players(p)
      if p != nplayer && other.lives != 0 &&
        abs(other.x - players(nplayer).x) < BlockWidth * 3 / 4 &&
        abs(other.y - players(nplayer).y) < BlockHeight * 3 / 4
      then
        other.dying = DeadTime
        other.electrify = 0
        count += 1
      p += 1
    count > 0

  /** True when nobody of the team is alive. */
  private def teamDead(team: Int): Boolean =
    var alive = false
    var i = 0
    while i < numPlayer do
      if players(i).team == team && players(i).lives != 0 then alive = true
      i += 1
    !alive

  /** InfectOtherPlayers: what happens when two players touch. */
  private[sim] def infectOtherPlayers(): Unit =
    def evil(a: Player, b: Player): Unit =
      a.illtime = 0
      a.evilill = 0
      a.illness = Health.IllRun
      a.health = Health.IllRun
      a.kick = 1
      a.invincible += BonusEvil
      a.phantom += BonusEvil
      if a.cloaking > 0 then a.cloaking = -(a.cloaking + BonusEvil) else a.cloaking -= BonusEvil
      a.revive += 1
      b.evilill = IllDeathTime
    def revive(dead: Player): Unit =
      if teamDead(dead.team) then game.numActive += 1
      dead.lives = 1
      dead.revive -= 1
    var p1 = 0
    while p1 < numPlayer do
      val ps1 = players(p1)
      var p2 = p1 + 1
      while p2 < numPlayer do
        val ps2 = players(p2)
        if abs(ps1.x - ps2.x) < IllX && abs(ps1.y - ps2.y) < IllY then
          if ps1.lives != 0 && ps2.lives != 0 then
            if ps1.evilill != 0 && ps2.invincible == 0 then evil(ps1, ps2)
            else if ps2.evilill != 0 && ps1.invincible == 0 then evil(ps2, ps1)
            if ps1.illness != ps2.illness then
              if ps2.invincible == 0 && ps1.illtime > ps2.illtime then
                ps2.illness = ps1.illness
                ps2.illtime = IllTime
              else if ps1.invincible == 0 && ps2.illtime > ps1.illtime then
                ps1.illness = ps2.illness
                ps1.illtime = IllTime
            if (ps2.junkie != 0 && ps1.invincible == 0) || ps1.junkie != 0 then
              ps1.junkie = maxJunkieTime()
            if (ps1.junkie != 0 && ps2.invincible == 0) || ps2.junkie != 0 then
              ps2.junkie = maxJunkieTime()
          else
            if ps2.lives != 0 && ps1.revive != 0 then revive(ps1)
            if ps1.lives != 0 && ps2.revive != 0 then revive(ps2)
        p2 += 1
      p1 += 1

  /** HaveAGloat: picks who mocks the dead player. Only the random numbers matter here. */
  private def haveAGloat(player: Int): Unit =
    var g = 0
    var done = false
    while !done && g < 6 do
      val other = rng.number(numPlayer)
      if other != player && players(other).lives > 0 then done = true
      g += 1

  /** True when the player stands on the square (x, y) or right next to it. */
  private def touches(ps: Player, x: Int, y: Int): Boolean =
    ps.x < (x + 1) * BlockWidth && ps.x > (x - 1) * BlockWidth && ps.y < y * BlockHeight &&
      ps.y > (y - 2) * BlockHeight

  /** KillPlayerAtGhost: a wall of the shrink appears on the square. */
  def killPlayerAtGhost(block: Int, x: Int, y: Int): Unit =
    var p = 0
    while p < numPlayer do
      val ps = players(p)
      if (ps.ghost == 0 || block == Tile.Void) && ps.lives > 0 && touches(ps, x, y) then
        ps.lives = 1
        ps.dying = DeadTime
      p += 1

  /** KillPlayerAt */
  def killPlayerAt(x: Int, y: Int): Unit =
    var p = 0
    while p < numPlayer do
      val ps = players(p)
      if ps.ghost == 0 && ps.lives > 0 && touches(ps, x, y) then
        ps.lives = 1
        ps.dying = DeadTime
      p += 1

  /** KillOtherPlayers */
  def killOtherPlayers(team: Int): Int =
    var count = 0
    var p = 0
    while p < numPlayer do
      if players(p).team != team && players(p).lives > 0 then
        players(p).dying = DeadTime
        count += 1
      p += 1
    count

  /** StunOtherPlayers */
  def stunOtherPlayers(team: Int, time: Int): Int =
    var count = 0
    var p = 0
    while p < numPlayer do
      if players(p).team != team && players(p).invincible == 0 then
        play(Sound.Stun, players(p))
        players(p).stunned = time
        count += 1
      p += 1
    count

  /** FartOnOtherPlayers: pushes away the players who are close. */
  def fartOnOtherPlayers(ps: Player): Boolean =
    if ps.stunned != 0 || ps.smelly != 0 then return false
    ps.smelly = SmellyTime
    var count = 0
    var p = 0
    while p < numPlayer do
      val ps1 = players(p)
      if !(ps1.lives == 0 || ps1.invincible != 0 || (ps.x == ps1.x && ps.y == ps1.y) ||
          abs(ps1.x - ps.x) >= BlockWidth * 2 || abs(ps1.y - ps.y) >= BlockHeight * 2)
      then
        ps1.farted = 20
        val ex = (ps1.x - ps.x) * BlockHeight
        val ey = (ps1.y - ps.y) * BlockWidth
        ps1.dIst match
          case Dir.Stop =>
            if abs(ex) >= abs(ey) then ps1.dSoll = if ex < 0 then Dir.Left else Dir.Right
            else ps1.dSoll = if ey < 0 then Dir.Up else Dir.Down
          case Dir.Right | Dir.Left => ps1.dSoll = if ex < 0 then Dir.Left else Dir.Right
          case Dir.Up | Dir.Down    => ps1.dSoll = if ey < 0 then Dir.Up else Dir.Down
          case _                    => ()
        ps1.illness = Health.IllRun
        ps1.illtime = 20
        ps1.stunned = 20
        count += 1
      p += 1
    count > 0

  /** SwapColorOtherPlayers: the other players exchange their colours. */
  def swapColorOtherPlayers(team: Int): Unit =
    if numPlayer == 2 then
      val c = sprite(players(0)).index
      sprite(players(0)).index = sprite(players(1)).index
      sprite(players(1)).index = c
    else
      val others = players.filter(ps => ps.team != team && ps.lives != 0)
      if others.length >= 2 then
        val first = sprite(others(0)).index
        var i = 0
        while i < others.length - 1 do
          sprite(others(i)).index = sprite(others(i + 1)).index
          i += 1
        sprite(others(others.length - 1)).index = first

  /** StealBombsOtherPlayers */
  def stealBombsOtherPlayers(team: Int): Int =
    var count = 0
    var p = 0
    while p < numPlayer do
      if players(p).team != team && players(p).bombs > 0 then
        players(p).bombs -= 1
        count += 1
      p += 1
    count

  /** StealRangeOtherPlayers */
  def stealRangeOtherPlayers(team: Int): Int =
    var count = 0
    var p = 0
    while p < numPlayer do
      if players(p).team != team && players(p).range > 1 then
        players(p).range -= 1
        count += 1
      p += 1
    count

  /** SwapPositionOtherPlayers: the other players exchange their places. */
  def swapPositionOtherPlayers(team: Int): Unit =
    def squareX(ps: Player) = (ps.x / BlockWidth) * BlockWidth
    def squareY(ps: Player) = (ps.y / BlockHeight) * BlockHeight
    var x = 0
    var y = 0
    var first = -1
    var count = 0
    var p = 0
    while p < numPlayer do
      val ps = players(p)
      if ps.team != team then
        count += 1
        if ps.lives != 0 then
          if first > -1 then
            players(first).x = squareX(ps)
            players(first).y = squareY(ps)
          else
            x = squareX(ps)
            y = squareY(ps)
          first = p
      p += 1
    if count > 1 && first > -1 then
      players(first).x = x
      players(first).y = y
    if numPlayer == 2 then
      x = squareX(players(0))
      y = squareY(players(0))
      players(0).x = squareX(players(1))
      players(0).y = squareY(players(1))
      players(1).x = x
      players(1).y = y

  /** DoFrog: the player jumps over squares. */
  def doFrog(ps: Player): Unit =
    var frogs = ps.frogger
    if ps.dIst != Dir.Stop then
      val ex = ps.x % BlockWidth
      val ey = ps.y % BlockHeight
      ps.dIst match
        case Dir.Down | Dir.Up    => ps.y -= ey + (flag(ps.dIst == Dir.Up) - 1) * BlockHeight
        case Dir.Right | Dir.Left => ps.x -= ex + (flag(ps.dIst == Dir.Left) - 1) * BlockWidth
        case _                    => ()
      frogs -= 1
    var ex = 0
    var ey = 0
    ps.dLook match
      case Dir.Down  => ey = 1
      case Dir.Up    => ey = -1
      case Dir.Right => ex = 1
      case Dir.Left  => ex = -1
      case _         => ()
    ps.x += ex * BlockWidth * frogs
    ps.y += ey * BlockHeight * frogs
    ps.x = math.max(0, math.min(14 * BlockWidth, ps.x))
    ps.y = math.max(-BlockHeight, math.min(11 * BlockHeight, ps.y))
    if map.checkMaze(ps.x / BlockWidth, ps.y / BlockHeight + 1) then
      display.move(sprite(ps), ps.x, ps.y)
      ps.lives = 1
      ps.dying = DeadTime
    ps.dSoll = Dir.Stop

  /** RevivePlayer: the player lost a life. */
  private def revivePlayer(ps: Player): Unit =
    import PlayerFlags.*
    ps.lives -= 1
    if ps.lives == 0 then
      sprite(ps).mode = Sprite.Unmapped
      play(Sound.Dead, ps)
      if teamDead(ps.team) then game.numActive -= 1
      map.distributeExtras(
        ps.bombs - level.minBombs,
        ps.range - level.minRange,
        ps.numExtras,
        ps.specialBombs
      )
    else
      play(Sound.Ouch, ps)
      map.distributeExtras(0, 0, ps.numExtras, ps.specialBombs)
    haveAGloat(ps.id)
    val flags = ps.revextraFlags & Mask
    def has(f: Int): Int = if f == flags then 1 else 0
    ps.invincible = NewInvincible
    ps.dying = 0
    ps.stunned = 0
    ps.illness = level.reviveHealth
    ps.health = level.reviveHealth
    ps.illtime = 0
    ps.teleport = 0
    ps.cloaking = 0
    ps.morphed = 0
    ps.numMorph = 0
    ps.evilill = 0
    ps.phantom = 0
    ps.through = 0
    ps.throughCount = 0
    ps.farted = has(RfFart)
    ps.smelly = 0
    ps.bfarter = has(RfBfart)
    if ps.remoteControl > 0 then bombs.ignitePlayersBombs(ps)
    ps.daleifing = 0
    ps.daleif = has(RfDaleif)
    ps.remoteControl = 0
    ps.kick = 0
    ps.airButton = 0
    ps.frogger = has(RfFrogger)
    ps.jumpButton = has(RfJump)
    ps.stop = has(RfStop)
    ps.suckButton = has(RfSuck)
    ps.phantom = if RfPhantom == flags then GameTime else 0
    ps.electrify = if RfElectrify == flags then ExtraElectrifyCount else 0
    if map.distribSpecial then ps.specialBombs = 0
    ps.numExtras = 0
    if RfRc == flags then ps.remoteControl = 1
    if RfTeleport == flags then ps.teleport = 1
    if (RfKick & ps.revextraFlags) != 0 then ps.kick = 1
    if RfMorph == flags then ps.numMorph = 1000
    if RfThrough == flags then
      ps.through = 1
      ps.throughCount = 255
    if RfSnipe == flags then ps.numSnipe = 1000
    ps.speed = 0
    if RfRevive == flags then ps.revive = 1
    ps.choiceBombType = BombType.Count
    display.resetMessage()
    if RfChoice == flags then
      ps.choiceBombType = choiceBombFrom(level.defaultBomb)
      if ps.lives != 0 then showChoice(ps)
    if RfAirpump == flags then ps.airButton = 1
    if RfCloak == flags then ps.cloaking = -GameTime
    if ps.sniping == 1 && bombs.ignitePlayersBombs(ps) != 0 then
      ps.sniping = 1
      ps.dSoll = Dir.Stop

  /** DoStunned: the player turns around. */
  private def doStunned(ps: Player): Unit =
    (ps.dLook + ps.stunned - 1) % 4 + Dir.Stop + 1 match
      case Dir.Down  => sprite(ps).anime = Anime.StopDown
      case Dir.Up    => sprite(ps).anime = Anime.StopUp
      case Dir.Left  => sprite(ps).anime = Anime.StopLeft
      case Dir.Right => sprite(ps).anime = Anime.StopRight
      case _         => ()
    ps.stunned -= 1

  /** DoDie */
  private def doDie(ps: Player): Unit =
    if ps.dying == DeadTime then sprite(ps).mode = Sprite.Mapped
    ps.dying -= 1
    sprite(ps).anime =
      if ps.lives > 1 then
        ps.dLook match
          case Dir.Left  => Anime.DamagedLeft
          case Dir.Up    => Anime.DamagedUp
          case Dir.Right => Anime.DamagedRight
          case _         => Anime.DamagedDown
      else
        ps.dLook match
          case Dir.Left  => Anime.DeadLeft
          case Dir.Up    => Anime.DeadUp
          case Dir.Right => Anime.DeadRight
          case _         => Anime.DeadDown

  /** DoEvilIll */
  private[sim] def doEvilIll(): Unit =
    var p = 0
    while p < numPlayer do
      val ps = players(p)
      if ps.lives != 0 && ps.evilill != 0 then
        if ps.evilill == 1 then ps.dying = DeadTime
        ps.evilill -= 1
      p += 1

  /** CheckPlayerNear: a player is on the square or next to it. */
  def checkPlayerNear(x: Int, y: Int): Boolean =
    var p = 0
    while p < numPlayer do
      if abs(x * BlockWidth - players(p).x) < BlockWidth &&
        abs(y * BlockHeight - BlockHeight - players(p).y) < BlockHeight
      then return true
      p += 1
    false

  /** DoAllPlayers: one frame for all the players, in a random order. */
  private[sim] def doAllPlayers(gameTime: Int): Unit =
    // at the end of the time, everybody dies
    if gameTime == GameTime - DeadTime + 1 then
      var p = 0
      while p < numPlayer do
        if players(p).lives > 0 then
          players(p).lives = 1
          players(p).dying = DeadTime
        p += 1
    val plist = Array.tabulate(numPlayer)(identity)
    var i = numPlayer - 1
    while i > 0 do
      val p = rng.number(i + 1)
      val player = plist(p)
      plist(p) = plist(i)
      plist(i) = player
      i -= 1
    var p = 0
    while p < numPlayer do
      val ps = players(plist(p))
      if ps.lives != 0 then
        ps.dying match
          case 0 =>
            if ps.morphed != 0 then doMorph(ps)
            else if ps.stunned != 0 then
              if ps.farted != 0 then
                doWalk(ps, gameTime)
                doStunned(ps)
                ps.farted -= 1
              else doStunned(ps)
            else doWalk(ps, gameTime)
            if ps.smelly != 0 then ps.smelly -= 1
            if ps.daleifing != 0 then ps.daleifing -= 1
          case 1 => revivePlayer(ps)
          case _ => doDie(ps)
      else if ps.revive != 0 then
        // a dead player who can come back is shown as a zombie
        var mode = Sprite.Mapped
        if ps.cloaking < 0 then
          ps.cloaking += 1
          mode = if (ps.cloaking & 1) != 0 then ps.disp else Sprite.Unmapped
        sprite(ps).mode = mode
        sprite(ps).anime = Anime.Zombie
      p += 1

  /** CheckPlayerHit: a player in the flames starts to die. */
  private[sim] def checkPlayerHit(): Unit =
    var p = 0
    while p < numPlayer do
      val ps = players(p)
      val gridx = (ps.x + (BlockWidth >> 1)) / BlockWidth
      val gridy = (ps.y + (BlockHeight >> 1)) / BlockHeight + 1
      if ps.lives != 0 && ps.invincible == 0 && ps.morphed == 0 && ps.dying == 0 &&
        map.checkExplosion(gridx, gridy)
      then ps.dying = DeadTime
      p += 1

object PlayerLogic:
  import Anime.*
  // the pictures of the wave and of the loser, by the frames that are left
  private val LaolaAnime = Array(Winner3, Winner2, Winner, Winner, Winner2, Winner3)
  private val LooserAnime =
    Array(Looser, Looser, Looser1, Looser1, Looser, Looser, Looser, Looser2, Looser2, Looser)
