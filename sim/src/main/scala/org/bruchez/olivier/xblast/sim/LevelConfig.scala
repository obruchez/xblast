// From level.c, info.c, player.c, shrink.c, scramble.c, func.c, bomb.c and map.c of XBlast TNT
// 2.10.4, (C) by Oliver Vogel and the XBlast TNT team. GPL-2.0-or-later.
package org.bruchez.olivier.xblast.sim

import Geom.*

/** Squares that appear (draw) or disappear (del) at a given frame. One bit per square in each row.
  */
final case class ScrambleData(time: Int, rows: Vector[Int])

/** What a level file says about the rules, as ParseLevel of the original reads it. */
final case class LevelConfig(
    /** [info] gameMode: one bit per letter of "R23456STDL" */
    gameMode: Int,
    // [player]
    minRange: Int,
    minBombs: Int,
    recLives: Int,
    specialBombs: Int,
    reviveHealth: Int,
    initHealth: Int,
    initFlags: Int,
    revFlags: Int,
    /** the start positions, in the order of the file */
    startPositions: Vector[(Int, Int)],
    playersAllowed: Int,
    // [shrink]
    shrinkType: Int,
    // [scrambleDraw], [scrambleDel]
    scrambleDraw: ScrambleData,
    scrambleDel: ScrambleData,
    // [func]: positions in LevelConfig.extraTable and LevelConfig.keyTable
    specialExtra: Int,
    specialKey: Int,
    // [bombs]: the three clicks are positions in LevelConfig.bombClickTable
    bombClick: Int,
    wallClick: Int,
    playerClick: Int,
    initialBombDir: Int,
    fuseTime: Int,
    hauntFactor: Int,
    defaultBomb: Int,
    specialBomb: Int,
    evilBomb: Int,
    ceilNasty: Int,
    gentleNasty: Int,
    rangeNasty: Int,
    nextNasty: Int,
    // [map]
    distribExtras: Int,
    /** limits out of 64 for bomb, range, illness, special and hidden bomb, each added to the last
      */
    extraProb: Vector[Int],
    slowMotionBurst: Int,
    /** 13 rows of 15 squares */
    rows: Vector[String],
    /** the name of the level, as the status bar shows it */
    name: String = "",
    /** [info] author and hint, for the screen before the level */
    author: String = "",
    hint: String = "",
    /** [graphics]: the picture of each of the 11 kinds of block */
    blocks: Vector[BlockPicture] = Vector.empty
):

  /** The steps of the shrink (ConfigLevelShrink). */
  lazy val shrinkTable: Array[ShrinkStep] = Shrink.table(shrinkType)

  /** The sound of the shrink that building the table leaves (`Sound.Spiral` or `Sound.Compound`),
    * or -1 when this shrink does not choose one: then the sound of the level played before stays.
    */
  lazy val shrinkSound: Int = Shrink.sound(shrinkType)

  /** The configuration as the oracle writes it (record "C" of a trace). */
  def dump: Array[Int] =
    val out = new StateBuffer
    out.put(gameMode)
    out.put(minRange)
    out.put(minBombs)
    out.put(recLives)
    out.put(specialBombs)
    out.put(reviveHealth)
    out.put(initHealth)
    out.put(initFlags)
    out.put(revFlags)
    out.put(playersAllowed)
    out.put(startPositions.length)
    startPositions.foreach { (x, y) =>
      out.put(x)
      out.put(y)
    }
    extraProb.foreach(out.put)
    out.put(distribExtras)
    out.put(specialExtra)
    out.put(specialKey)
    out.put(bombClick)
    out.put(wallClick)
    out.put(playerClick)
    out.put(initialBombDir)
    out.put(fuseTime)
    out.put(hauntFactor)
    out.put(defaultBomb)
    out.put(specialBomb)
    out.put(evilBomb)
    out.put(ceilNasty)
    out.put(gentleNasty)
    out.put(rangeNasty)
    out.put(nextNasty)
    out.put(slowMotionBurst)
    blocks.foreach { block =>
      out.put(block.fg)
      out.put(block.bg)
      out.put(block.add)
      out.put(block.name.length)
      block.name.foreach(c => out.put(c.toInt))
    }
    out.put(shrinkType)
    out.put(shrinkTable.length)
    shrinkTable.foreach { step =>
      out.put(step.time)
      out.put(step.block)
      out.put(step.x)
      out.put(step.y)
    }
    out.toArray

/** The picture of a kind of block in a level: a file of `image/block`, as it is, or with the three
  * colours that the level gives it (see `Colouring.cch` in `media`).
  */
final case class BlockPicture(
    name: String,
    fg: Int = XbColor.Invalid,
    bg: Int = XbColor.Invalid,
    add: Int = XbColor.Invalid
):
  def coloured: Boolean = fg != XbColor.Invalid

object LevelConfig:

  /** the kinds of block of a level (MAX_BLOCK) */
  val MaxBlock = 11

  // player.c
  val healthTable = new ConvTable(
    "bomb" -> Health.IllBomb,
    "empty" -> Health.IllEmpty,
    "healthy" -> Health.Healthy,
    "invisible" -> Health.IllInvisible,
    "malfunction" -> Health.IllMalfunction,
    "mini" -> Health.IllMini,
    "reverse" -> Health.IllReverse,
    "reverse2" -> Health.IllReverse2,
    "run" -> Health.IllRun,
    "slow" -> Health.IllSlow,
    "teleport" -> Health.IllTeleport
  )

  val initFlagsTable = new ConvTable(
    "airpump" -> PlayerFlags.LfAirpump,
    "bfarter" -> PlayerFlags.LfBfart,
    "choicebombtype" -> PlayerFlags.LfChoice,
    "cloak" -> PlayerFlags.LfCloak,
    "daleif" -> PlayerFlags.LfDaleif,
    "electrify" -> PlayerFlags.LfElectrify,
    "farter" -> PlayerFlags.LfFart,
    "frogger" -> PlayerFlags.LfFrogger,
    "jump" -> PlayerFlags.LfJump,
    "kick" -> PlayerFlags.LfKick,
    "morph" -> PlayerFlags.LfMorph,
    "none" -> 0,
    "phantom" -> PlayerFlags.LfPhantom,
    "rc" -> PlayerFlags.LfRc,
    "revive" -> PlayerFlags.LfRevive,
    "snipe" -> PlayerFlags.LfSnipe,
    "stop" -> PlayerFlags.LfStop,
    "sucker" -> PlayerFlags.LfSuck,
    "teleport" -> PlayerFlags.LfTeleport,
    "through" -> PlayerFlags.LfThrough
  )

  val reviveFlagsTable = new ConvTable(
    "airpump" -> PlayerFlags.RfAirpump,
    "bfarter" -> PlayerFlags.RfBfart,
    "choicebombtype" -> PlayerFlags.RfChoice,
    "cloak" -> PlayerFlags.RfCloak,
    "daleif" -> PlayerFlags.RfDaleif,
    "electrify" -> PlayerFlags.RfElectrify,
    "farter" -> PlayerFlags.RfFart,
    "frogger" -> PlayerFlags.RfFrogger,
    "jump" -> PlayerFlags.RfJump,
    "kick" -> PlayerFlags.RfKick,
    "morph" -> PlayerFlags.RfMorph,
    "none" -> 0,
    "phantom" -> PlayerFlags.RfPhantom,
    "rc" -> PlayerFlags.RfRc,
    "revive" -> PlayerFlags.RfRevive,
    "snipe" -> PlayerFlags.RfSnipe,
    "stop" -> PlayerFlags.RfStop,
    "sucker" -> PlayerFlags.RfSuck,
    "teleport" -> PlayerFlags.RfTeleport,
    "through" -> PlayerFlags.RfThrough
  )

  // shrink.c
  val shrinkTable = new ConvTable(
    "circle" -> ShrinkType.Circle,
    "compound" -> ShrinkType.Compound,
    "compound2F" -> ShrinkType.Compound2F,
    "compoundExtra" -> ShrinkType.CompoundExtra,
    "compoundF" -> ShrinkType.CompoundF,
    "compoundSolid" -> ShrinkType.CompoundSolid,
    "constrictWave" -> ShrinkType.ConstrictWave,
    "diag" -> ShrinkType.Diag,
    "down" -> ShrinkType.Down,
    "downF" -> ShrinkType.DownF,
    "earlySpiral" -> ShrinkType.EarlySpiral,
    "horizontal" -> ShrinkType.Horiz,
    "istyCompound2F" -> ShrinkType.IstyCompound2F,
    "istySpiral" -> ShrinkType.IstySpiral3,
    "lazyCompoundF" -> ShrinkType.LazyCompoundF,
    "move" -> ShrinkType.Move,
    "outwardExtra" -> ShrinkType.OutwardExtra,
    "outwardSpiral" -> ShrinkType.OutwardSpiral,
    "quad" -> ShrinkType.Quad,
    "savageCompound" -> ShrinkType.SavageCompound,
    "speedSpiral" -> ShrinkType.SpeedSpiral,
    "spiral" -> ShrinkType.Spiral,
    "spiral23" -> ShrinkType.Spiral23,
    "spiral3" -> ShrinkType.Spiral3,
    "spiral5" -> ShrinkType.Spiral5,
    "spiralLego" -> ShrinkType.SpiralLego,
    "spiralPlus" -> ShrinkType.SpiralPlus,
    "void" -> ShrinkType.Void
  )

  /** func.c, extraTable: the special extra of a level. The value is the position in the table. */
  val extraNames: Vector[String] = Vector(
    "air",
    "bfarter",
    "choicebombtype",
    "cloak",
    "daleif",
    "electrify",
    "evilgrail",
    "farter",
    "frogger",
    "ghost",
    "holyGrail",
    "igniteAll",
    "invincible",
    "jump",
    "junkie",
    "kick",
    "life",
    "longStunned",
    "mayhem",
    "morph",
    "multiple",
    "phantom",
    "poison",
    "rc",
    "revive",
    "slow",
    "snipe",
    "specialBomb",
    "speed",
    "speed2",
    "steal",
    "stop",
    "stunOthers",
    "sucker",
    "swapcolor",
    "swapposition",
    "teleport",
    "through",
    "void"
  )
  val extraTable = new ConvTable(extraNames.zipWithIndex*)
  val ExtraVoid: Int = extraNames.indexOf("void")

  /** func.c, keyTable: what the special key does. The value is the position in the table. */
  val keyNames: Vector[String] = Vector(
    "air",
    "bfarter",
    "choicebombtype",
    "cloak",
    "electrify",
    "farter",
    "frogger",
    "jump",
    "morph",
    "rc",
    "snipe",
    "specialBomb",
    "stop",
    "sucker",
    "teleport",
    "through",
    "void"
  )
  val keyTable = new ConvTable(keyNames.zipWithIndex*)
  val KeyVoid: Int = keyNames.indexOf("void")

  /** bomb.c, bombClickTable: what a bomb does when it hits something. "none" and "null" are the
    * same; the value is the position of "none".
    */
  val bombClickNames: Vector[String] = Vector(
    "anticlockwise",
    "clockwise",
    "contact",
    "initial",
    "none",
    "null",
    "randomdir",
    "rebound",
    "snooker",
    "split",
    "thru"
  )
  val ClickNone: Int = bombClickNames.indexOf("none")
  val bombClickTable = new ConvTable(
    bombClickNames.zipWithIndex.map((name, i) => name -> (if name == "null" then ClickNone else i))*
  )

  // the next three tables are not sorted in the original: "stop", "normal" and "none" are never
  // found, and the caller falls back to the same value
  val bombDirTable = new ConvTable(
    "down" -> Dir.Down,
    "left" -> Dir.Left,
    "right" -> Dir.Right,
    "up" -> Dir.Up,
    "stop" -> Dir.Stop
  )

  val fuseTimeTable = new ConvTable(
    "long" -> BombTime.LongFuse,
    "short" -> BombTime.ShortFuse,
    "normal" -> BombTime.Normal
  )

  val hauntFactorTable = new ConvTable(
    "fast" -> BombTime.HauntFast,
    "slow" -> BombTime.HauntSlow,
    "none" -> BombTime.HauntNone
  )

  val bombTypeTable = new ConvTable(
    "blastnow" -> BombType.BlastNow,
    "changedirectionathalf" -> BombType.ChangeDirectionAtHalf,
    "close" -> BombType.Close,
    "column" -> BombType.Column,
    "comb" -> BombType.Comb,
    "construction" -> BombType.Construction,
    "default" -> BombType.Default,
    "destruction" -> BombType.Destruction,
    "diagional" -> BombType.DiagThreeBombs,
    "distance" -> BombType.Distance,
    "farpyro2" -> BombType.FarPyro,
    "firecracker" -> BombType.Firecracker,
    "firecracker2" -> BombType.Firecracker2,
    "fungus" -> BombType.Fungus,
    "grenade" -> BombType.Grenade,
    "lucky" -> BombType.Lucky,
    "mine" -> BombType.Mine,
    "napalm" -> BombType.Napalm,
    "normal" -> BombType.Normal,
    "nuclear" -> BombType.Nuclear,
    "parallel" -> BombType.Parallel,
    "parasol" -> BombType.Parasol,
    "protectbombs" -> BombType.ProtectBombs,
    "psycho" -> BombType.Psycho,
    "pyro" -> BombType.Pyro,
    "pyro2" -> BombType.Pyro2,
    "random" -> BombType.Random,
    "renovation" -> BombType.Renovation,
    "ringofire" -> BombType.RingOfFire,
    "row" -> BombType.Row,
    "scissor" -> BombType.Scissor,
    "scissor2" -> BombType.Scissor2,
    "search" -> BombType.Search,
    "short" -> BombType.Short,
    "snipe" -> BombType.Snipe,
    "threebombs" -> BombType.ThreeBombs,
    "trianglebombs" -> BombType.TriangleBombs
  )

  // map.c
  val distribExtraTable = new ConvTable(
    "all" -> ExtraDistribution.All,
    "double" -> ExtraDistribution.Double,
    "get" -> ExtraDistribution.Get,
    "none" -> ExtraDistribution.None,
    "single" -> ExtraDistribution.Single,
    "special" -> ExtraDistribution.Special
  )

  /** The letters of a map row. */
  val tileOfChar: Map[Char, Int] = Map(
    '_' -> Tile.Free,
    'B' -> Tile.Block,
    'R' -> Tile.BlockRise,
    'X' -> Tile.Extra,
    'b' -> Tile.Bomb,
    'r' -> Tile.Range,
    's' -> Tile.Sick,
    'q' -> Tile.Special,
    'v' -> Tile.Void,
    'e' -> Tile.Evil,
    'V' -> Tile.Background
  )

  private def twoDigits(i: Int) = (if i < 10 then "0" else "") + i
  private def threeDigits(i: Int) = (if i < 100 then "0" else "") + twoDigits(i)

  /** ParseLevel: reads the rules of a level, or says what is wrong with the file. */
  def parse(file: IniFile): Either[String, LevelConfig] =
    for
      info <- file.section("info").toRight("section [info] is missing")
      gameModeText <- info.string("gameMode").toRight("[info] gameMode is missing")
      gameMode = parseGameMode(gameModeText)
      player <- file.section("player").toRight("section [player] is missing")
      minBombs <- player.int("bombs").toRight("[player] bombs is missing")
      minRange <- player.int("range").toRight("[player] range is missing")
      startPositions = parseStartPositions(player)
      _ <- Either.cond(startPositions.nonEmpty, (), "[player] has no start position")
      playersAllowed = parsePlayersAllowed(gameMode)
      _ <- Either.cond(playersAllowed != 0, (), "[info] gameMode allows no game")
      shrink <- file.section("shrink").toRight("section [shrink] is missing")
      scrambleDraw <- parseScramble(file.section("scrambleDraw"), "scrambleDraw")
      scrambleDel <- parseScramble(file.section("scrambleDel"), "scrambleDel")
      func <- file.section("func").toRight("section [func] is missing")
      bombs <- file.section("bombs").toRight("section [bombs] is missing")
      map <- file.section("map").toRight("section [map] is missing")
      rows <- parseRows(map)
      graphics <- file.section("graphics").toRight("section [graphics] is missing")
      blocks <- parseBlocks(graphics)
    yield
      // [bombs]: the nasty walls need both nastyGentle and nastyRange
      val nasty =
        for
          gentle <- bombs.int("nastyGentle")
          range <- bombs.int("nastyRange")
        yield
          val div = bombs.int("nextNasty").filter(_ != 0).getOrElse(1)
          (gentle * GameTime, range, BombTime.NastyInc / div)
      val (gentleNasty, rangeNasty, nextNasty) =
        nasty.getOrElse((0, 0, GameTime + BombTime.NastyInc + 1))
      // [map]: each limit is the last one plus 64 * percent / 100
      val extraProb = Vector("probBomb", "probRange", "probVirus", "probSpecial", "probHidden")
        .scanLeft(0)((sum, key) => sum + map.int(key).fold(0)(prob => 64 * prob / 100))
        .tail
      LevelConfig(
        gameMode = gameMode,
        minRange = minRange,
        minBombs = minBombs,
        recLives = player.int("reclives").getOrElse(0),
        specialBombs = player.int("specialBombs").getOrElse(0),
        reviveHealth = player.convert("reviveVirus", healthTable).getOrElse(Health.Healthy),
        initHealth = player.convert("initVirus", healthTable).getOrElse(Health.Healthy),
        initFlags = player.flags("initExtra", initFlagsTable).getOrElse(0),
        revFlags = player.flags("reviveExtra", reviveFlagsTable).getOrElse(0),
        startPositions = startPositions,
        playersAllowed = playersAllowed,
        name = info.string("name").getOrElse(""),
        author = info.string("author").getOrElse(""),
        hint = info.string("hint").getOrElse(""),
        blocks = blocks,
        shrinkType = shrink.convert("type", shrinkTable).getOrElse(ShrinkType.Void),
        scrambleDraw = scrambleDraw,
        scrambleDel = scrambleDel,
        specialExtra = func.convert("extra", extraTable).getOrElse(ExtraVoid),
        specialKey = func.convert("key", keyTable).getOrElse(KeyVoid),
        bombClick = bombs.convert("bombClick", bombClickTable).getOrElse(ClickNone),
        wallClick = bombs.convert("wallClick", bombClickTable).getOrElse(ClickNone),
        playerClick = bombs.convert("playerClick", bombClickTable).getOrElse(ClickNone),
        initialBombDir = bombs.convert("direction", bombDirTable).getOrElse(Dir.Stop),
        fuseTime = bombs.convert("fuseTime", fuseTimeTable).getOrElse(BombTime.Normal),
        hauntFactor = bombs.convert("haunt", hauntFactorTable).getOrElse(BombTime.HauntNone),
        defaultBomb = bombs.convert("default", bombTypeTable).getOrElse(BombType.Normal),
        specialBomb = bombs.convert("special", bombTypeTable).getOrElse(BombType.Normal),
        evilBomb = bombs.convert("hidden", bombTypeTable).getOrElse(BombType.Normal),
        ceilNasty = bombs.int("nastyCeil").getOrElse(0),
        gentleNasty = gentleNasty,
        rangeNasty = rangeNasty,
        nextNasty = nextNasty,
        distribExtras =
          map.convert("extraDistribution", distribExtraTable).getOrElse(ExtraDistribution.None),
        extraProb = extraProb,
        slowMotionBurst = map.int("slowMotionBurst").getOrElse(1),
        rows = rows
      )

  /** Reads a level from the text of its file (one character per byte, ISO-8859-1). */
  def parse(text: String): Either[String, LevelConfig] = parse(IniFile.parse(text))

  /** ParseLevelInfo: a letter counts when it is at its place in "R23456STDL". */
  private def parseGameMode(text: String): Int =
    val letters = "R23456STDL"
    var mode = 0
    var i = 0
    while i < text.length && i < letters.length do
      if text.charAt(i) == letters.charAt(i) then mode |= 1 << i
      i += 1
    mode

  /** ParseLevelPlayers: pos1, pos2, ... up to the first one that is missing or outside the map. */
  private def parseStartPositions(player: IniSection): Vector[(Int, Int)] =
    Iterator
      .from(1)
      .take(MaxPlayer)
      .map(k => player.pos("pos" + k))
      .takeWhile {
        case Some((x, y)) => x > 0 && y > 0 && x <= MazeW && y <= MazeH
        case None         => false
      }
      .flatten
      .toVector

  /** ParseLevelPlayers: the largest number of players that the game mode allows, from 2 to 6. */
  private def parsePlayersAllowed(gameMode: Int): Int =
    (5 to 1 by -1).find(i => (gameMode & (1 << i)) != 0).fold(0)(_ + 1)

  /** SetScrambleData */
  private def parseScramble(
      section: Option[IniSection],
      name: String
  ): Either[String, ScrambleData] =
    // a scramble that never happens
    val never = ScrambleData(GameTime + Scramble.Raise + 1, Vector.fill(MazeH)(0))
    section.flatMap(s => s.float("time").map(time => (s, time))) match
      case None             => Right(never)
      case Some((s, fTime)) =>
        for
          numBlocks <- s.int("numBlocks").toRight(s"[$name] numBlocks is missing")
          positions <- (0 until numBlocks).foldLeft[Either[String, List[(Int, Int)]]](Right(Nil)) {
            (acc, i) =>
              for
                list <- acc
                pos <- s
                  .pos("pos" + threeDigits(i))
                  .toRight(s"[$name] pos${threeDigits(i)} is missing")
                _ <- Either.cond(
                  pos._1 >= 0 && pos._1 < MazeW && pos._2 >= 0 && pos._2 < MazeH,
                  (),
                  s"[$name] pos${threeDigits(i)} is outside the map"
                )
              yield pos :: list
          }
        yield
          val rows = new Array[Int](MazeH)
          positions.foreach((x, y) => rows(y) |= 1 << x)
          ScrambleData((fTime * GameTime).toInt, rows.toVector)

  /** ParseLevelMap: 13 rows; only the first 15 characters of a row count. */
  /** ParseLevelGraphics: `block00` to `block10`, each one the name of a picture, alone or with
    * three colours.
    */
  private def parseBlocks(graphics: IniSection): Either[String, Vector[BlockPicture]] =
    val parsed = Vector.tabulate(MaxBlock) { i =>
      val key = "block" + twoDigits(i)
      graphics.string(key).toRight(s"[graphics] $key is missing").flatMap { value =>
        IniFile.split(value) match
          case Array(name)              => Right(BlockPicture(name))
          case Array(name, fg, bg, add) =>
            val colors = Vector(fg, bg, add).map(XbColor.parse)
            if colors.contains(XbColor.Invalid) then Left(s"[graphics] $key: bad colour")
            else Right(BlockPicture(name, colors(0), colors(1), colors(2)))
          case _ => Left(s"[graphics] $key: a name, or a name and three colours")
      }
    }
    parsed.collectFirst { case Left(problem) => problem } match
      case Some(problem) => Left(problem)
      case None          => Right(parsed.collect { case Right(block) => block })

  private def parseRows(map: IniSection): Either[String, Vector[String]] =
    (0 until MazeH).foldLeft[Either[String, Vector[String]]](Right(Vector.empty)) { (acc, y) =>
      val key = "row" + twoDigits(y)
      for
        rows <- acc
        row <- map.string(key).toRight(s"[map] $key is missing")
        _ <- Either.cond(
          row.length >= MazeW && row.take(MazeW).forall(tileOfChar.contains),
          (),
          s"[map] $key is invalid"
        )
      yield rows :+ row.take(MazeW)
    }

/** Numbers of scramble.c. */
object Scramble:
  val Raise = 4
