// From bot.c of XBlast TNT 2.10.4, (C) by Oliver Vogel and the XBlast TNT team. GPL-2.0-or-later.
package org.bruchez.olivier.xblast.sim

import scala.collection.mutable

import Geom.*

/** The bots of the original: computer players that choose their keys from the state of the game.
  *
  * One object plays all the bots of a game, from its first level to its last one: like in the
  * original, the bots share their memory, and a part of it stays from one bot to the next and from
  * one level to the next.
  *
  * The bots are not part of the rules. They only give keys, like a player does.
  *
  * @param seed
  *   the seed of rand() of the C library, which the bots use for their random choices
  */
final class Bots(seed: Int):

  import Bots.*

  private val rand = new LibcRand(seed)

  // The three tables of the bots, one number per square of the map: how safe a square is
  // (laby_perf), if the search has seen it (laby_visit), when the shrink takes it (laby_shrink).
  // The original uses them without checking x and y. Like in the oracle (oracle/src/w_bot.c),
  // they have zeros around them: what is written outside a table stays there.
  private val Size = MazeW * MazeH
  private val Guard = MapState.Guard
  private val PerfBase = Guard
  private val VisitBase = PerfBase + Size + Guard
  private val ShrinkBase = VisitBase + Size + Guard
  private val mem = new Array[Int](ShrinkBase + Size + Guard)

  private def read(i: Int): Int = if i >= 0 && i < mem.length then mem(i) else 0
  private def write(i: Int, value: Int): Unit = if i >= 0 && i < mem.length then mem(i) = value

  private def perf(x: Int, y: Int): Int = read(PerfBase + x * MazeH + y)
  private def perfSet(x: Int, y: Int, value: Int): Unit = write(PerfBase + x * MazeH + y, value)
  private def visit(x: Int, y: Int): Int = read(VisitBase + x * MazeH + y)
  private def visitSet(x: Int, y: Int, value: Int): Unit = write(VisitBase + x * MazeH + y, value)
  private def shrink(x: Int, y: Int): Int = read(ShrinkBase + x * MazeH + y)
  private def shrinkSet(x: Int, y: Int, value: Int): Unit =
    write(ShrinkBase + x * MazeH + y, value)

  // bombes_tmp: a copy of the bombs of the game, to see where they will explode. The original
  // copies all the bombs to a table of 100, from place 1; here the bombs after the 99th are lost.
  private val MaxBombs = 100
  private val bx = new Array[Int](MaxBombs)
  private val by = new Array[Int](MaxBombs)
  private val bdx = new Array[Int](MaxBombs)
  private val bdy = new Array[Int](MaxBombs)
  private val bdir = new Array[Int](MaxBombs)
  private val brange = new Array[Int](MaxBombs)
  private val bcount = new Array[Int](MaxBombs)
  private val btype = new Array[Int](MaxBombs)

  private val vote = new Array[Int](NbDir)
  private val perfMax = new Array[Int](NbDir)
  private var votePoser = false
  private var voteSpecial = false

  // the squares that the search still has to look at: x, y, time, malus
  private val queue = mutable.ArrayDeque.empty[Array[Int]]

  // the time of the game as the bots know it: the frame played last
  private var botTime = 0
  private var tempsJeu = 0
  private var numBot = 0
  private var nbEnnemisVivants = 0
  private var dureeDeplacement = 0
  private var bonusExtra = 0

  // what the original keeps in static variables of its functions: all the bots share them
  private var oldDir = 0
  private var oldDx = 0
  private var oldDy = 0
  private var compteur = 0

  private var game: Game = null.asInstanceOf[Game]
  private def map = game.map
  private def bombs = game.bombs
  private def level = game.level

  /** The keys of one frame: for each player, the action byte of a bot, or 0 for a player who is not
    * a bot. To call once per frame, before `Game.step`.
    */
  def actions(game: Game, isBot: Int => Boolean): Vector[Int] =
    this.game = game
    val result = Vector.tabulate(game.players.length) { i =>
      if isBot(i) then gestionBot(i) else 0
    }
    // GameTurn gives the bots the time of the frame that is played now
    botTime = game.gameTime + 1
    result

  // ---- small helpers ----

  private def dxOf(dir: Int): Int = if dir == Left then -1 else if dir == Right then 1 else 0
  private def dyOf(dir: Int): Int = if dir == Up then -1 else if dir == Down then 1 else 0

  private def enfiler(x: Int, y: Int, temps: Int, malus: Int): Unit =
    // the original keeps these four numbers in 16 bits
    queue.append(Array(x.toShort.toInt, y.toShort.toInt, temps.toShort.toInt, malus.toShort.toInt))

  private def portee(ps: Player): Int = if ps.illness == Health.IllMini then 1 else ps.range

  /** test_murs: no vote for a direction with a wall. */
  private def testMurs(ps: Player): Int =
    val x = ps.x / BlockWidth
    val y = ps.y / BlockHeight + 1
    var murs = 0
    if map.checkMaze(x, y - 1) then
      vote(Up) = MalusMort
      murs += 1
    if map.checkMaze(x - 1, y) then
      vote(Left) = MalusMort
      murs += 1
    if map.checkMaze(x, y + 1) then
      vote(Down) = MalusMort
      murs += 1
    if map.checkMaze(x + 1, y) then
      vote(Right) = MalusMort
      murs += 1
    murs

  private def bombeTrouveeTmp(x: Int, y: Int): Int =
    var i = 0
    while i < MaxBombs do
      if brange(i) != -1 && bx(i) == x && by(i) == y then return i
      i += 1
    -1

  /** developpe_bombe_tmp: the squares that a bomb reaches are dangerous. */
  private def developpe(range: Int, mx: Int, my: Int, bombType: Int, count: Int): Unit =
    var i = 1
    while i <= range && map.checkMazeOpen(mx + i - 1, my) do
      if mx + i < MazeW && perf(mx, my) + i < perf(mx + i, my) then
        perfSet(mx + i, my, perf(mx, my) + i * count)
      i += 1
    i = 1
    while i <= range && map.checkMazeOpen(mx - i + 1, my) do
      if mx - i >= 0 && perf(mx, my) + i < perf(mx - i, my) then
        perfSet(mx - i, my, perf(mx, my) + i * count)
      i += 1
    i = 1
    while i <= range && map.checkMazeOpen(mx, my + i - 1) do
      if my + i < MazeH && perf(mx, my) + i < perf(mx, my + i) then
        perfSet(mx, my + i, perf(mx, my) + i * count)
      i += 1
    i = 1
    while i <= range && map.checkMazeOpen(mx, my - i + 1) do
      if my - i >= 0 && perf(mx, my) + i < perf(mx, my - i) then
        perfSet(mx, my - i, perf(mx, my) + i * count)
      i += 1
    if bombType == BombType.Napalm then
      i = -2
      while i <= 2 do
        val part = range / (math.abs(i) + 1)
        if mx + i < MazeW && mx + i >= 0 then developpe(part, mx + i, my, BombType.Normal, count)
        if my + i < MazeH && my + i >= 0 then developpe(part, mx, my + i, BombType.Normal, count)
        i += 1
    if bombType == BombType.Grenade then
      if range == 1 then
        developpe(0, mx - 1, my - 1, BombType.BlastNow, count)
        developpe(0, mx + 1, my - 1, BombType.BlastNow, count)
        developpe(0, mx - 1, my + 1, BombType.BlastNow, count)
        developpe(0, mx + 1, my + 1, BombType.BlastNow, count)
      else
        i = -(range - 1)
        while i <= range - 1 do
          var j = -(range - 1)
          while j <= range - 1 do
            developpe(1, mx + i, my + j, BombType.BlastNow, count)
            j += 1
          i += 1

  /** def_score_extra: is the special extra of the level good or bad for this bot? */
  private def defScoreExtra(ps: Player): Unit =
    bonusExtra = BonusExtra
    val extra = level.specialExtra
    if extra == ExtraSlow then
      bonusExtra =
        if ps.iniextraFlags == 0 then -BonusSimple / 2
        else if ps.revextraFlags == 0 then -BonusSimple / 2
        else 0
    if extra == ExtraStunOthers then bonusExtra = -2 * BonusSimple
    if extra == ExtraJunkie && ps.junkie == 0 then bonusExtra = -5 * BonusSimple
    if extra == ExtraPoison then bonusExtra = -10 * BonusSimple

  /** score_bonus: what is under the square. */
  private def scoreBonus(x: Int, y: Int): Int =
    val bonus = map.blockExtra(x, y)
    if bonus == Tile.Bomb || bonus == Tile.Range then BonusSimple + 200
    else if bonus == Tile.Special || bonus == Tile.Extra then
      if level.specialExtra != ExtraPoison then bonusExtra else -BonusSimple
    else if bonus == Tile.Evil then -BonusSimple
    else 0

  /** score_explose: is a bomb here useful against the blocks? */
  private def scoreExplose(x: Int, y: Int, porteeBombe: Int): Int =
    var explose = 0
    var dir = 1
    while dir < NbDir do
      val dx = dxOf(dir)
      val dy = dyOf(dir)
      var i = 1
      while map.checkMazeFree(x + i * dx, y + i * dy) && i <= porteeBombe do i += 1
      if map.blockExtra(x + i * dx, y + i * dy) == Tile.Extra then explose += BonusExplose
      else explose -= scoreBonus(x + i * dx, y + i * dy) / 4
      dir += 1
    explose + 75

  /** score_tue: is a bomb here a danger for another player? Also counts the enemies alive. */
  private def scoreTue(x: Int, y: Int, porteeBombe: Int): Int =
    var tue = 0
    var xmin = -1
    var xmax = -1
    var ymin = -1
    var ymax = -1
    var j = 1
    while j <= porteeBombe do
      if xmin == -1 && (!map.checkMazeFree(x - j, y) || j == porteeBombe) then xmin = x - j
      if xmax == -1 && (!map.checkMazeFree(x + j, y) || j == porteeBombe) then xmax = x + j
      if ymin == -1 && (!map.checkMazeFree(x, y - j) || j == porteeBombe) then ymin = y - j
      if ymax == -1 && (!map.checkMazeFree(x, y + j) || j == porteeBombe) then ymax = y + j
      j += 1
    nbEnnemisVivants = 0
    val players = game.players
    val me = players(numBot)
    j = 0
    while j < players.length do
      val ps = players(j)
      if j != numBot && ps.lives != 0 then
        val jx = ps.x / BlockWidth
        val jy = ps.y / BlockHeight + 1
        var points = BonusTue
        // do not kill a partner
        if ps.team == me.team then points = -points else nbEnnemisVivants += 1
        if x == jx && ymin <= jy && jy <= ymax then tue += points
        if y == jy && x != jx && xmin <= jx && jx <= xmax then tue += points
        if x == jx && y == jy then
          // stay away from a player with a bad illness
          val ill = ps.illness
          if ill == Health.IllBomb || ill == Health.IllSlow || ill == Health.IllMini ||
            ill == Health.IllEmpty || ill == Health.IllMalfunction || ill == Health.IllTeleport ||
            ps.junkie != 0
          then tue -= BonusSimple
        else tue += points
      j += 1
    tue

  /** score_shrink: will the shrink take this square soon? */
  private def scoreShrink(x: Int, y: Int, temps: Int): Int =
    val left = shrink(x, y) - (temps + tempsJeu)
    if left <= 16 then MalusMort
    else if left <= 50 then -BonusExtra
    else if left <= 100 then -BonusSimple
    else 0

  /** teste_case: how good is this square, then the search goes on from it. */
  private def testeCase(c: Array[Int], dirInit: Int, ps: Player): Unit =
    val cx = c(0)
    val cy = c(1)
    val temps = c(2)
    var perfHere = perf(cx, cy) - temps
    val porteeBombe = portee(ps)
    val invincible = ps.invincible - temps
    var tourne = ps.stunned - temps
    if invincible > 0 then perfHere += invincible
    if tourne < 0 then tourne = 0
    // a bomb explodes on the way
    if perfHere <= 4 then return
    if scoreShrink(cx, cy, temps) == MalusMort then return
    var score = scoreBonus(cx, cy)
    if score <= -500 then return
    val malus = math.min(c(3), score)
    score += scoreExplose(cx, cy, porteeBombe)
    score += scoreTue(cx, cy, porteeBombe)
    score += scoreShrink(cx, cy, temps)
    perfHere += score
    if perfHere > 10 * LongFuse then perfHere += malus
    perfMax(dirInit) = math.max(perfMax(dirInit), perfHere)
    var dir = 1
    while dir < NbDir do
      val nx = cx + dxOf(dir)
      val ny = cy + dyOf(dir)
      if visit(nx, ny) == 0 && !map.checkMaze(nx, ny) then
        if ps.kick != 0 || !bombs.checkBomb(nx, ny) then
          enfiler(nx, ny, temps + dureeDeplacement + tourne, malus)
          visitSet(nx, ny, 1)
      dir += 1

  /** init_laby_shrink: when the shrink takes each square. */
  private def initLabyShrink(): Unit =
    var x = 0
    while x < MazeW do
      var y = 0
      while y < MazeH do
        shrinkSet(x, y, 2 * GameTime)
        y += 1
      x += 1
    // the steps of the shrink that are still to come
    val table = level.shrinkTable
    var i = game.shrinkPosition
    while table(i).time < 2 * GameTime do
      val step = table(i)
      if shrink(step.x, step.y) > step.time then shrinkSet(step.x, step.y, step.time)
      i += 1
    // the blocks that come up
    val scramble = level.scrambleDraw
    val temps = scramble.time - 4
    var y = 0
    while y < MazeH do
      val row = scramble.rows(y)
      if row != 0 then
        x = 0
        while x < MazeW do
          if (row & (1 << x)) != 0 && shrink(x, y) > temps then shrinkSet(x, y, temps)
          x += 1
      y += 1

  private def initLabyVisit(x: Int, y: Int): Unit =
    java.util.Arrays.fill(mem, VisitBase, VisitBase + Size, 0)
    visitSet(x, y, 1)

  /** The bomb number i of the copy explodes now, for the search. */
  private def explodeTmp(i: Int): Unit =
    if perf(bx(i), by(i)) > -bcount(i) then
      perfSet(bx(i), by(i), -bcount(i))
      developpe(brange(i), bx(i), by(i), btype(i), -bcount(i))
    else developpe(brange(i), bx(i), by(i), BombType.Normal, -bcount(i))
    brange(i) = -1

  /** One of the three clicks of a moving bomb of the copy (bomb, wall or player). */
  private def clickTmp(i: Int, click: Int, dx: Int, dy: Int, what: Int): Unit =
    def stop(): Unit =
      bdir(i) = Dir.Stop
      bdx(i) = 0
      bdy(i) = 0
    if click == ClickNone then stop()
    else if click == ClickInitial then
      bdir(i) = bombs.currentInitialBombDir
      bdx(i) = dxOf(bdir(i))
      bdy(i) = dyOf(bdir(i))
    else if click == ClickThru then ()
    else if click == ClickSnooker && what == HitBomb then
      val other = bombeTrouveeTmp(bx(i) + dx, by(i) + dy)
      bdir(other) = bdir(i)
      bdx(other) = bdx(other) * math.abs(dx)
      bdy(other) = bdy(other) * math.abs(dy)
      stop()
    else if click == ClickContact then
      stop()
      if perf(bx(i), by(i)) > -bcount(i) then perfSet(bx(i), by(i), -bcount(i))
      developpe(brange(i), bx(i), by(i), btype(i), -bcount(i))
      brange(i) = -1
    // the original has no case for "clockwise": it tests "contact" twice
    else if click == ClickAnticlockwise then
      bdir(i) = turnAnticlockwise(bdir(i))
      bdx(i) = 0
      bdy(i) = 0
    else if click == ClickRandomdir then
      // against a wall, the original multiplies after it cuts the number: 0, almost always
      bdir(i) = if what == HitWall then rand.unit() * MaxDir else rand.scaled(4) + 1
      bdx(i) = 0
      bdy(i) = 0
    else if click == ClickRebound then bdir(i) = turnOpposite(bdir(i))

  /** calc_laby_perf: plays the bombs of the copy until they have all exploded. */
  private def calcLabyPerf(): Unit =
    val players = game.players
    // first the bombs that explode now
    var i = 0
    while i < MaxBombs do
      if brange(i) != -1 && bcount(i) >= 0 then explodeTmp(i)
      i += 1
    var temps = 0
    while temps < LongFuse do
      i = 0
      while i < MaxBombs do
        if brange(i) != -1 then
          if temps == -bcount(i) || perf(bx(i), by(i)) <= temps then explodeTmp(i)
          else if bdir(i) != Dir.Stop then
            var dx = dxOf(bdir(i))
            var dy = dyOf(bdir(i))
            if bdx(i) * dx >= 0 && bdy(i) * dy >= 0 && bombeTrouveeTmp(bx(i) + dx, by(i) + dy) >= 0
            then clickTmp(i, level.bombClick, dx, dy, HitBomb)
            else if bdx(i) == 0 && bdy(i) == 0 && !map.checkMazeFree(bx(i) + dx, by(i) + dy) then
              clickTmp(i, level.wallClick, dx, dy, HitWall)
            else
              var p = 0
              var found = false
              while !found && p < players.length do
                val ps = players(p)
                if ps.invincible == 0 &&
                  math.abs(bx(i) * BlockWidth + bdx(i) - ps.x) < BombTime.BombStunX &&
                  math.abs(by(i) * BlockHeight + bdy(i) - ps.y - BlockHeight) < BombTime.BombStunY
                then found = true
                else p += 1
              if found then clickTmp(i, level.playerClick, dx, dy, HitPlayer)
            dx = dxOf(bdir(i))
            dy = dyOf(bdir(i))
            bdy(i) += dy * BombTime.BombVy
            bdx(i) += dx * BombTime.BombVx
            if bdx(i) * dx >= BlockWidth / 2 then
              bdx(i) -= dx * BlockWidth
              bx(i) += dx
            if bdy(i) * dy >= BlockHeight / 2 then
              bdy(i) -= dy * BlockHeight
              by(i) += dy
            if bx(i) < 0 then bx(i) = 0
            if by(i) < 0 then by(i) = 0
            // the way of a moving bomb is not a good place
            perfSet(bx(i), by(i), math.min(perf(bx(i), by(i)), 50 * LongFuse - 500 + temps * 4))
        i += 1
      // the original then lets the "fungus" bombs grow, at a time that it reads outside a table
      // of three numbers: with the zeros of the oracle, this never happens
      temps += 1

  /** init_laby_perf and init_laby_perf_biscotte: copies the bombs of the game, then plays them.
    * With `mine`, the bombs of this bot explode at once (its remote control).
    */
  private def initLabyPerf(mine: Boolean): Unit =
    java.util.Arrays.fill(mem, PerfBase, PerfBase + Size, 50 * LongFuse)
    java.util.Arrays.fill(brange, -1)
    var i = 1
    var bomb = bombs.firstBomb
    while bomb != null do
      if i < MaxBombs then
        bx(i) = bomb.x
        by(i) = bomb.y
        bdx(i) = bomb.dx
        bdy(i) = bomb.dy
        bdir(i) = bomb.dir
        brange(i) = bomb.range
        bcount(i) = bomb.count
        btype(i) = bomb.bombType
        val owner = bomb.player
        if mine && owner != null && owner.id == numBot then bcount(i) = 0
      i += 1
      bomb = bomb.next
    calcLabyPerf()

  /** dirige_vers_bonus: -1 for a poison, 1 for an extra, 0 for nothing. */
  private def dirigeVersBonus(x: Int, y: Int, dir: Int): Int =
    val nx = x + dxOf(dir)
    val ny = y + dyOf(dir)
    val tile = map.block(nx, ny)
    if tile == Tile.Special && level.specialExtra == ExtraPoison then -1
    else if tile == Tile.Bomb || tile == Tile.Range || tile == Tile.Special then 1
    else 0

  /** parcours_par_niveau: looks for the best square, starting in each direction. */
  private def parcoursParNiveau(ps: Player): Unit =
    val x = ps.x / BlockWidth
    val y = ps.y / BlockHeight + 1
    val porteeBombe = portee(ps)
    perfMax(Stop) = scoreShrink(x, y, ps.stunned)
    if perfMax(Stop) > MalusMort then perfMax(Stop) += perf(x, y) + ps.invincible
    if perfMax(Stop) == 50 * LongFuse then
      perfMax(Stop) += scoreExplose(x, y, porteeBombe)
      perfMax(Stop) += scoreTue(x, y, porteeBombe)
    perfMax(Stop) += 60
    var dir = 1
    while dir < NbDir do
      val nx = x + dxOf(dir)
      val ny = y + dyOf(dir)
      initLabyVisit(x, y)
      if !map.checkMaze(nx, ny) && scoreShrink(nx, ny, ps.stunned) > MalusMort &&
        dirigeVersBonus(x, y, dir) != -1 && !bombs.checkBomb(nx, ny)
      then
        val malus = math.min(0, scoreBonus(nx, ny))
        enfiler(nx, ny, dureeDeplacement + ps.stunned, malus)
        while queue.nonEmpty do testeCase(queue.removeHead(), dir, ps)
      dir += 1

  /** souhaite_poser_bombe */
  private def souhaitePoserBombe(ps: Player): Boolean =
    val mx = ps.x / BlockWidth
    val my = ps.y / BlockHeight + 1
    val porteeBombe = portee(ps)
    if bombs.checkBomb(mx, my) then false
    else if ps.illness == Health.IllEmpty || ps.illness == Health.IllTeleport ||
      ps.illness == Health.IllMalfunction
    then false
    else if ps.bombs == 0 then false
    else
      val score = scoreExplose(mx, my, porteeBombe) + scoreTue(mx, my, porteeBombe)
      if score < 0 then false
      else if score == 0 && rand.scaled(ProbPoser) != 0 then false
      else nbEnnemisVivants > 0

  /** choix_direction: the best direction and its score, as (direction, score). */
  private def choixDirection(): (Int, Int) =
    var choixDir = Stop
    var maxPerf = 0
    var dir = 0
    while dir < NbDir do
      // a small random bonus for a safe square
      if perfMax(dir) > 10 * LongFuse then perfMax(dir) += rand.scaled(10)
      if dir == oldDir && dir == 0 then perfMax(dir) -= 100
      if perfMax(dir) > maxPerf then
        maxPerf = perfMax(dir)
        choixDir = dir
      else if perfMax(dir) == maxPerf && rand.unit() * 5 == dir then choixDir = dir
      dir += 1
    dir = 0
    while dir < NbDir do
      var dir1 = 0
      while dir1 < NbDir do
        if perfMax(dir) == perfMax(dir1) && dir != dir1 && dir < dir1 then
          if dir == oldDir then perfMax(dir) += 75 else perfMax(dir) += 1
        dir1 += 1
      dir += 1
    dir = 0
    while dir < NbDir do
      if perfMax(dir) > maxPerf then
        maxPerf = perfMax(dir)
        choixDir = dir
      dir += 1
    java.util.Arrays.fill(perfMax, 0)
    oldDir = choixDir
    (choixDir, maxPerf)

  /** test_biscotte: use the remote control now? */
  private def testBiscotte(ps: Player): Boolean =
    val x = ps.x / BlockWidth
    val y = ps.y / BlockHeight + 1
    val securiteInit = perf(x, y)
    var mesBombes = 0
    var bomb = bombs.firstBomb
    while bomb != null do
      if bomb.player eq ps then
        mesBombes += 1
        initLabyPerf(mine = true)
      bomb = bomb.next
    mesBombes > 0 && (perf(x, y) == securiteInit || ps.invincible > 5)

  /** actions: the direction to go, and whether to drop a bomb or to use the special key. */
  private def chooseActions(ps: Player): Unit =
    var dx = 0
    var dy = 0
    val x = ps.x / BlockWidth
    val y = ps.y / BlockHeight + 1
    defScoreExtra(ps)
    initLabyPerf(mine = false)
    parcoursParNiveau(ps)
    var (choixDir, maxPerf) = choixDirection()
    votePoser = false
    if souhaitePoserBombe(ps) then
      // the time of the fuse: the original reads it outside its table, 0 with the oracle
      val dureeMeche = 0
      parcoursParNiveau(ps)
      var dir = 0
      while !votePoser && dir < NbDir do
        if perfMax(dir) > 10 * LongFuse || dureeMeche < ps.invincible then votePoser = true
        dir += 1
      if votePoser then
        val (d, m) = choixDirection()
        choixDir = d
        maxPerf = m
        // no bomb on the way to an extra
        if dirigeVersBonus(x, y, choixDir) != 0 then votePoser = false
        if !(ps.remoteControl > 0) then
          // no bomb without a place to escape
          var blocked = true
          dx = dxOf(choixDir)
          dy = dyOf(choixDir)
          if !bombs.checkBomb(x - oldDx, y - oldDy) then blocked = false
          def open(ox: Int, oy: Int): Boolean =
            map.checkMazeFree2(x + ox, y + oy) && !bombs.checkBomb(x + ox, y + oy)
          if dx - 1 != 0 && dy != 0 && open(dx - 1, dy) then blocked = false
          if dx != 0 && dy + 1 != 0 && open(dx, dy + 1) then blocked = false
          if dx != 0 && dy - 1 != 0 && open(dx, dy - 1) then blocked = false
          if dx + 1 != 0 && dy != 0 && open(dx + 1, dy) then blocked = false
          if blocked then votePoser = false
          if oldDx == -dx && oldDy == -dy then votePoser = false
          if ps.invincible > 5 && ps.remoteControl > 0 then votePoser = true
    // about to die: drop a bomb anyway and move
    if maxPerf <= 30 then
      vote(Stop) -= 300
      votePoser = true
    voteSpecial = false
    if ps.remoteControl > 0 && (maxPerf > 10 * LongFuse || ps.invincible > 5) && testBiscotte(ps)
    then
      voteSpecial = true
      choixDir = Stop
      votePoser = false
    if ps.numMorph > 0 then voteSpecial = true
    if ps.teleport > 0 && maxPerf < 50 then
      voteSpecial = true
      choixDir = Stop
      votePoser = false
    vote(choixDir) += 200
    oldDy = dy
    oldDx = dx

  private def inversion(dir: Int): Int = dir match
    case Dir.Up    => Dir.Down
    case Dir.Down  => Dir.Up
    case Dir.Left  => Dir.Right
    case Dir.Right => Dir.Left
    case other     => other

  /** decoince: between two squares with a bomb ahead, turn back, but only every fifth time. */
  private def decoince(dir: Int): Int =
    compteur += 1
    if compteur > 4 then
      compteur = 0
      dir
    else Dir.Default

  /** repose_en_mourant: a last bomb, if it can hit an enemy. */
  private def reposeEnMourant(ps: Player): Boolean =
    val mx = (ps.x + 0.5 * BlockWidth).toInt / BlockWidth
    val my = (ps.y + 0.5 * BlockHeight).toInt / BlockHeight + 1
    scoreTue(mx, my, portee(ps)) >= 0 && nbEnnemisVivants > 0

  /** gestionBot: the keys of one bot for this frame, as an action byte. */
  private def gestionBot(numeroBot: Int): Int =
    val ps = game.players(numeroBot)
    var paDir = Dir.Default
    var paBomb = false
    var paSpecial = false
    numBot = numeroBot
    val mx = ps.x / BlockWidth
    val my = ps.y / BlockHeight + 1
    dureeDeplacement =
      if ps.illness == Health.IllRun then FastSpeed
      else if ps.illness == Health.IllSlow then SlowSpeed
      else NormalSpeed
    tempsJeu = botTime
    if tempsJeu == 1 then initLabyShrink()
    val inverse = ps.illness == Health.IllReverse
    if ps.x % BlockWidth != 0 || ps.y % BlockHeight != 0 ||
      (ps.dIst == Dir.Stop && tempsJeu % 3 != 0)
    then
      // between two squares: go on, but not into a bomb that cannot be kicked
      val kick = ps.kick != 0
      ps.dIst match
        case Dir.Up =>
          if bombs.checkBomb(mx, my) && !(kick && map.checkMazeFree2(mx, my - 1)) then
            paDir = decoince(Dir.Down)
        case Dir.Down =>
          if bombs.checkBomb(mx, my + 1) && !(kick && map.checkMazeFree2(mx, my + 2)) then
            paDir = decoince(Dir.Up)
        case Dir.Left =>
          if bombs.checkBomb(mx, my) && !(kick && map.checkMazeFree2(mx - 1, my)) then
            paDir = decoince(Dir.Right)
        case Dir.Right =>
          if bombs.checkBomb(mx + 1, my) && !(kick && map.checkMazeFree2(mx + 2, my)) then
            paDir = decoince(Dir.Left)
        case _ => ()
      if ps.dying != 0 then paBomb = reposeEnMourant(ps)
      if inverse then paDir = inversion(paDir)
    else
      java.util.Arrays.fill(vote, 0)
      testMurs(ps)
      chooseActions(ps)
      var max = MalusMort
      var choice = -1
      var j = 0
      while j < NbDir do
        if vote(j) > max then
          max = vote(j)
          choice = j
        j += 1
      choice match
        case Stop  => paDir = if ps.dIst == Dir.Stop then Dir.Default else Dir.Stop
        case Up    => paDir = Dir.Up
        case Left  => paDir = Dir.Left
        case Down  => paDir = Dir.Down
        case Right => paDir = Dir.Right
        case _     => ()
      if votePoser then paBomb = true
      if voteSpecial then paSpecial = true
      if inverse then paDir = inversion(paDir)
    val dirBits = paDir match
      case Dir.Stop  => 1
      case Dir.Up    => 2
      case Dir.Left  => 3
      case Dir.Down  => 4
      case Dir.Right => 5
      case _         => 0
    dirBits | (if paBomb then 0x08 else 0) | (if paSpecial then 0x10 else 0)

object Bots:
  // bot.h: the directions of the bots are the ones of the game
  private val NbDir = 5
  private val Stop = Dir.Stop
  private val Up = Dir.Up
  private val Left = Dir.Left
  private val Down = Dir.Down
  private val Right = Dir.Right
  private val MaxDir = 7

  private val ProbPoser = 10
  private val BonusExplose = 40
  private val BonusTue = 60
  private val BonusSimple = 100
  private val BonusExtra = 200
  private val MalusMort = -1000
  private val SlowSpeed = 16
  private val NormalSpeed = 8
  private val FastSpeed = 4
  private val LongFuse = BombTime.LongFuse

  private val HitBomb = 0
  private val HitWall = 1
  private val HitPlayer = 2

  private val ExtraSlow = LevelConfig.extraNames.indexOf("slow")
  private val ExtraStunOthers = LevelConfig.extraNames.indexOf("stunOthers")
  private val ExtraJunkie = LevelConfig.extraNames.indexOf("junkie")
  private val ExtraPoison = LevelConfig.extraNames.indexOf("poison")

  private val ClickNone = LevelConfig.ClickNone
  private val ClickInitial = LevelConfig.bombClickNames.indexOf("initial")
  private val ClickThru = LevelConfig.bombClickNames.indexOf("thru")
  private val ClickSnooker = LevelConfig.bombClickNames.indexOf("snooker")
  private val ClickContact = LevelConfig.bombClickNames.indexOf("contact")
  private val ClickAnticlockwise = LevelConfig.bombClickNames.indexOf("anticlockwise")
  private val ClickRandomdir = LevelConfig.bombClickNames.indexOf("randomdir")
  private val ClickRebound = LevelConfig.bombClickNames.indexOf("rebound")

  // one more place than the six directions, like MAX_DIR of the original
  private val turnAnticlockwise =
    Array(Dir.Stop, Dir.Left, Dir.Down, Dir.Right, Dir.Up, Dir.Default, 0)
  private val turnOpposite = Array(Dir.Stop, Dir.Down, Dir.Right, Dir.Up, Dir.Left, Dir.Default, 0)
