// From xblast.h, geom.h, map.h, bomb.h and player.h of XBlast TNT 2.10.4, (C) by Oliver Vogel and
// the XBlast TNT team. GPL-2.0-or-later.
package org.bruchez.olivier.xblast.sim

/** Sizes and times of the game. One frame is 1/20 s. */
object Geom:
  val BaseX = 8
  val BaseY = 6
  val BlockWidth = 64
  val BlockHeight = 48
  val MazeW = 15
  val MazeH = 13
  val MaxPlayer = 6

  /** Size of the level in pixels. */
  val PixW = MazeW * BlockWidth
  val PixH = MazeH * BlockHeight

  /** Frames a player takes to die. */
  val DeadTime = 8

  /** Length of a level in frames: 60 * 48 + 8. */
  val GameTime = 2888

/** BMMapTile: what a square of the map holds. */
object Tile:
  val Evil = -2
  val Background = -1
  val Free = 0
  val Burned = 1
  val Block = 2
  val BlockRise = 3
  val Extra = 4
  val ExtraOpen = 5
  val Bomb = 6
  val Range = 7
  val Sick = 8
  val Special = 9
  val Void = 10

/** BMDirection */
object Dir:
  val Stop = 0
  val Up = 1
  val Left = 2
  val Down = 3
  val Right = 4
  val Default = 5
  val All = 6

/** BMHealth */
object Health:
  val Healthy = 0
  val IllBomb = 1
  val IllSlow = 2
  val IllRun = 3
  val IllMini = 4
  val IllEmpty = 5
  val IllInvisible = 6
  val IllMalfunction = 7
  val IllReverse = 8
  val IllReverse2 = 9
  val IllTeleport = 10

/** BMBombType */
object BombType:
  val Evil = -3
  val Special = -2
  val Default = -1
  val Normal = 0
  val Napalm = 1
  val BlastNow = 2
  val Close = 3
  val Firecracker = 4
  val Firecracker2 = 5
  val Construction = 6
  val ThreeBombs = 7
  val Grenade = 8
  val TriangleBombs = 9
  val Destruction = 10
  val Fungus = 11
  val Renovation = 12
  val Pyro = 13
  val Pyro2 = 14
  val Random = 15
  val Short = 16
  val DiagThreeBombs = 17
  val Scissor = 18
  val Scissor2 = 19
  val Parallel = 20
  val Distance = 21
  val Lucky = 22
  val Parasol = 23
  val Comb = 24
  val FarPyro = 25
  val Nuclear = 26
  val ProtectBombs = 27
  val RingOfFire = 28
  val Mine = 29
  val Row = 30
  val Column = 31
  val Psycho = 32
  val Search = 33
  val ChangeDirectionAtHalf = 34
  val Snipe = 35
  val Count = 36

  /** bomb_name_choice: the names of the types that a player can pick with the "choice" extra. */
  val choiceNames: Array[String | Null] = Array(
    "Normal",
    "Napalm",
    "blastnow",
    "close",
    "firecracker",
    "firecracker2",
    "Construction",
    "threebombs",
    "Grenade",
    "triangle",
    "Destruction",
    "Fungus",
    "Renovation",
    "Pyro",
    "pyro2",
    "random",
    "short",
    "Diagonal",
    "Scissor",
    "Anti Scissor",
    "Parallel",
    "Distance",
    "Lucky",
    "Parasol",
    "Comb",
    null,
    null,
    "Protection",
    "ringoffire",
    "Auto Mine",
    null,
    null,
    null,
    "Searching",
    null,
    null,
    null
  )

  /** bomb_name_choice: the types a player can pick with the "choice" extra have a name. */
  val hasChoiceName: Array[Boolean] = Array(
    true, true, true, true, true, true, true, true, true, true, true, true, true, true, true, true,
    true, true, true, true, true, true, true, true, true, false, false, true, true, true, false,
    false, false, true, false, false, false
  )

/** Times of the bombs (bomb.h, bomb.c, xblast.h). */
object BombTime:
  val Normal = 64
  val ShortFuse = 32
  val LongFuse = 128
  val BombVx = 2 * Geom.BaseX
  val BombVy = 2 * Geom.BaseY
  val MaxBombAnime = 17
  val BombStunX = 4 * Geom.BaseX
  val BombStunY = 4 * Geom.BaseY

  /** BOMB_SEARCH_X and BOMB_SEARCH_Y: 2.5 squares */
  val BombSearchX = 160
  val BombSearchY = 120

  /** one bomb out of 32 goes wrong, and waits 2 to 6 fuse times more */
  val BombErrorProb = 32
  val BombDelay = 5

  /** BMBurnOut: the directions where an explosion is finished */
  val BoRight = 1
  val BoLeft = 2
  val BoUp = 4
  val BoDown = 8
  val BoTotal = 15
  val HauntNone = 0
  val HauntFast = 10
  val HauntSlow = 35

  /** NASTY_INC is "GAME_TIME/12" without brackets in the original. */
  val NastyInc = Geom.GameTime / 12

/** enum BMExtraDistribution: what happens to the extras of a dead player. */
object ExtraDistribution:
  val None = 0
  val Single = 1
  val All = 2
  val Special = 3
  val Get = 4
  val Double = 5

/** XBShrinkType */
object ShrinkType:
  val Void = 0
  val Spiral = 1
  val SpeedSpiral = 2
  val SpiralPlus = 3
  val Spiral3 = 4
  val Spiral23 = 5
  val SpiralLego = 6
  val EarlySpiral = 7
  val Compound = 8
  val CompoundF = 9
  val Compound2F = 10
  val LazyCompoundF = 11
  val CompoundSolid = 12
  val SavageCompound = 13
  val CompoundExtra = 14
  val Down = 15
  val DownF = 16
  val Quad = 17
  val ConstrictWave = 18
  val OutwardSpiral = 19
  val Horiz = 20
  val Circle = 21
  val Move = 22
  val IstySpiral3 = 23
  val IstyCompound2F = 24
  val Diag = 25
  val OutwardExtra = 26
  val Spiral5 = 27

/** The extras a player can start a level with, or get back when revived (player.c).
  *
  * These are numbers, not bits, but the original combines them with "or" and compares the result
  * with "==": a level with two start extras gives a mix. This is kept.
  */
object PlayerFlags:
  val LfKick = 1 << 29
  val RfKick = 1 << 30
  val LfRc = 1
  val RfRc = 2
  val LfTeleport = 4
  val RfTeleport = 5
  val LfAirpump = 7
  val RfAirpump = 8
  val LfCloak = 10
  val RfCloak = 11
  val LfMorph = 13
  val RfMorph = 14
  val LfSnipe = 16
  val RfSnipe = 17
  val LfFrogger = 19
  val RfFrogger = 20
  val LfFart = 22
  val RfFart = 23
  val LfBfart = 25
  val RfBfart = 26
  val LfChoice = 28
  val RfChoice = 29
  val LfStop = 31
  val RfStop = 32
  val LfPhantom = 34
  val RfPhantom = 35
  val LfElectrify = 37
  val RfElectrify = 38
  val LfDaleif = 40
  val RfDaleif = 41
  val LfSuck = 43
  val RfSuck = 44
  val LfRevive = 46
  val RfRevive = 47
  val LfJump = 48
  val RfJump = 49
  val LfReverse2 = 50
  val RfReverse2 = 51
  val LfThrough = 52
  val RfThrough = 53

  /** The original only looks at the low 22 bits: (0xffffff) >> 2. */
  val Mask = 0xffffff >> 2

/** Other numbers of player.h, player.c and sprite.h. */
object PlayerConst:
  val NewInvincible = 64
  val ExtraInvincible = 160
  val ExtraInvisible = 256
  val ExtraGhostTime = 256
  val ExtraThroughTime = 64
  val ExtraElectrifyCount = 4
  val TeleportTime = 20
  val StunTime = 16
  val SmellyTime = 30
  val DaleifTime = 5
  val BonusEvil = 2 * ExtraInvisible
  val IllDeathTime = Geom.GameTime / 8
  val StepHori = Geom.BaseX
  val StepVert = Geom.BaseY
  val MaxRange = 10
  val IllTime = 256
  val IllX = 4 * Geom.BaseX
  val IllY = 5 * Geom.BaseY
  val JunkieIllTime = IllTime
  val JunkieStunTime = 12
  val JunkieTime1 = 360
  val JunkieTime2 = 210
  val JunkieTime3 = 60

  /** distance from the edge of a square where a player meets a bomb, in steps */
  val BombStep = 2

  /** MAX_ILL: the number of values of BMHealth. A random illness is "1 + random(MAX_ILL)", so it
    * can be MAX_ILL itself: an illness without any effect.
    */
  val MaxIll = 11
  val AbortNone = 0
  val AbortTrue = 1
  val AbortCancel = 2
  val SpmUnmapped = 0
  val SpmMapped = 1 << 1

  /** network.h: nobody won, or several teams are left */
  val TeamNoWinner = 255
  val TeamLocalAsync = 254
