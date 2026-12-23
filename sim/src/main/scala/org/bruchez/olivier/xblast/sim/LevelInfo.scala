package org.bruchez.olivier.xblast.sim

/** The lines that the original shows before a level, in three boxes: what the players start with,
  * how the level behaves, and its extras (info.c, and the ConfigLevel functions of player.c,
  * shrink.c, func.c, bomb.c and map.c).
  *
  * Each box holds seven lines at most: the original drops the rest.
  */
final case class LevelInfo(player: Vector[String], level: Vector[String], extra: Vector[String])

object LevelInfo:

  /** MAX_INFO */
  val MaxLines = 7

  // player.c
  private val healthNames = Vector(
    "random bombing",
    "slowdown",
    "running",
    "mini bombs",
    "",
    "invisibility",
    "malfunctions",
    "reverse controls",
    "reverse(2) controls",
    "random teleporting"
  )

  private def health(kind: String, value: Int): Option[String] =
    if value < 1 || value > healthNames.length then None
    else if value == Health.IllEmpty then
      Some(if kind == "Revived with" then "Revived with bombs while healthy"
      else "No bomb while healthy")
    else Some(s"$kind ${healthNames(value - 1)}")

  /** One extra that the players can have from the start, or after they lose a life. */
  private def flag(
      init: Int,
      revive: Int,
      lf: Int,
      rf: Int,
      both: String,
      atStart: String,
      revived: String
  ): Option[String] =
    if init == lf then Some(if revive == rf then both else atStart)
    else if revive == rf then Some(revived)
    else None

  private def players(c: LevelConfig): Vector[String] =
    import PlayerFlags.*
    // the original only looks at the low bits of the flags here: the kick, a high bit, never
    // gets its line
    val init = c.initFlags & 0x3fffff
    val revive = c.revFlags & 0x3fffff
    val bombs = c.minBombs match
      case 0 => "No bomb"
      case 1 => "1 bomb"
      case n => s"$n bombs"
    val range = c.minRange match
      case 0 => "No initial range"
      case 1 => "Only mini bombs"
      case n => s"Initial range $n"
    val ill =
      if c.initHealth == c.reviveHealth then health("Permanent", c.initHealth).toVector
      else health("Initial", c.initHealth).toVector ++ health("Revived with", c.reviveHealth)
    Vector(bombs, range) ++ ill ++ Vector(
      flag(
        init,
        revive,
        LfDaleif,
        RfDaleif,
        "Daleif as default",
        "Initial Daleif",
        "Revived with Daleif"
      ),
      flag(
        init,
        revive,
        LfRc,
        RfRc,
        "Remote control as default",
        "Initial remote control",
        "Revived with remote control"
      ),
      flag(init, revive, LfJump, RfJump, "Jump as default", "Initial Jump", "Revived with Jump"),
      flag(
        init,
        revive,
        LfAirpump,
        RfAirpump,
        "Airpump as default",
        "Initial airpump",
        "Revived with airpump"
      ),
      flag(
        init,
        revive,
        LfCloak,
        RfCloak,
        "Cloak as default",
        "Initial cloak",
        "Revived with cloak"
      ),
      flag(
        init,
        revive,
        LfMorph,
        RfMorph,
        "Morphing as default",
        "Initial morphing",
        "Revived with morphing"
      ),
      flag(
        init,
        revive,
        LfThrough,
        RfThrough,
        "Throughing as default",
        "Initial throughing",
        "Revived with throughing"
      ),
      flag(
        init,
        revive,
        LfSuck,
        RfSuck,
        "Sucker as default",
        "Initial sucker",
        "Revived with sucker"
      )
    ).flatten

  // shrink.c, shrinkName
  private val shrinkNames: Map[Int, String] =
    import ShrinkType.*
    Map(
      Spiral -> "Spiral shrinking at half time",
      SpeedSpiral -> "Fast spiral shrinking at half time",
      SpiralPlus -> "Spiral shrinking at half time",
      Spiral3 -> "3 level spiral shrinking at half time",
      Spiral23 -> "Fast spiral shrinking at half time",
      SpiralLego -> "1 level spiral shrinking at three quarter of time",
      EarlySpiral -> "Spiral shrinking just before half time",
      Compound -> "Continuous compound shrinking",
      CompoundF -> "Continuous compound shrinking",
      Compound2F -> "2 level compound shrinking",
      LazyCompoundF -> "Lazy compound shrinking",
      CompoundSolid -> "Continuous compound shrinking",
      SavageCompound -> "Double continous compound shrinking",
      CompoundExtra -> "Compound shrinking with blastables",
      Down -> "Continuous downward shrinking",
      DownF -> "Continuous downward shrinking",
      Quad -> "Quad shrinking at half time",
      ConstrictWave -> "3 level wave shrink at half time",
      OutwardSpiral -> "Anticlockwise outward spiralling shrink",
      Horiz -> "Early Horizontal shrink ",
      Circle -> "Cirlcle shrink (rephrase)",
      Move -> "Moving shrink (rephrase)",
      IstySpiral3 -> "Isty spiral 3 (rephrase)",
      IstyCompound2F -> "Isty compound 2F (rephrase)",
      Diag -> "Diagonal shrink (rephrase)",
      OutwardExtra -> "Outward compound extra (rephrase)",
      Spiral5 -> "Spiral5 (rephrase)"
    )

  // bomb.c, bombName: by bomb type; the types without a name get no line
  private val bombNames: Vector[String] = Vector(
    "",
    "Napalm bomb",
    "Instant bomb",
    "",
    "Firecracker",
    "",
    "Construction bomb",
    "Three bomb",
    "Grenade",
    "Triangle bomb",
    "Destruction bomb",
    "Fungus bomb",
    "Renovation bomb",
    "Pyro bomb",
    "",
    "Random bomb",
    "Fast bomb",
    "Diagonal bomb",
    "Scissor bomb >",
    "Scissor bomb <",
    "Parallel bomb",
    "Distance bomb",
    "Lucky bomb",
    "Parasol bomb",
    "Combo bomb",
    "Farpyro bomb",
    "Nuclear bomb",
    "Protection bomb",
    "Ring of Fire",
    "Mine",
    "Row",
    "Column",
    "Psycho"
  )

  // The table of the original has no name for the last three bomb types (search, change of
  // direction, snipe). The original reads past its end: as it is compiled for the oracle, it
  // finds the table of the directions there, and shows "Bombs are going up as default".
  private val pastTheTable: Map[Int, String] = Map(
    BombType.ChangeDirectionAtHalf -> "Bombs are going up",
    BombType.Snipe -> "Bombs are going left"
  )

  private def bombName(kind: Int, asCompiled: Boolean): Option[String] =
    bombNames
      .lift(kind)
      .filter(_.nonEmpty)
      .orElse(if asCompiled then pastTheTable.get(kind) else None)

  private def click(names: (String, String)*)(value: Int): Option[String] =
    names.collectFirst {
      case (name, text) if LevelConfig.bombClickNames.indexOf(name) == value => text
    }

  private val bombClick = click(
    "rebound" -> "Bombs rebound from others",
    "contact" -> "Bombs explode on contact with others",
    "clockwise" -> "Bombs turn clockwise on hitting others",
    "anticlockwise" -> "Bombs turn anticlockwise on hitting others",
    "randomdir" -> "Bombs bounce off randomly from others",
    "snooker" -> "Bombs are snooker bombs",
    "split" -> "Bombs split with contact off Bombs"
  )

  private val wallClick = click(
    "rebound" -> "Bombs rebound off walls",
    "contact" -> "Bombs explode on contact with walls",
    "clockwise" -> "Bombs turn clockwise on hitting walls",
    "anticlockwise" -> "Bombs turn anticlockwise on hitting walls",
    "randomdir" -> "Bombs bounce off randomly of walls",
    "split" -> "Bombs split with contact off Walls"
  )

  private val playerClick = click(
    "thru" -> "Bombs stun players running through",
    "contact" -> "Bombs explode on contact with players",
    "rebound" -> "Bombs rebound off players",
    "split" -> "Bombs split with contact off players"
  )

  private def bombs(c: LevelConfig, asCompiled: Boolean): Vector[String] =
    val special = bombName(c.specialBomb, asCompiled)
    val hasSpecialBombs = c.specialExtra == LevelConfig.extraNames.indexOf("specialBomb")
    Vector(
      bombName(c.defaultBomb, asCompiled).map(name => s"$name as default"),
      special.filter(_ => c.specialBombs != 0).map(name => s"${c.specialBombs} ${name}s"),
      special.filter(_ => hasSpecialBombs).map(name => s"$name as an extra"),
      bombName(c.evilBomb, asCompiled).map(name => s"Hidden ${name}s"),
      c.fuseTime match
        case BombTime.LongFuse  => Some("All bombs are long fused")
        case BombTime.ShortFuse => Some("All bombs are short fused")
        case _                  => None
      ,
      c.initialBombDir match
        case Dir.Up    => Some("Bombs are going up")
        case Dir.Left  => Some("Bombs are going left")
        case Dir.Down  => Some("Bombs are falling down")
        case Dir.Right => Some("Bombs are going right")
        case _         => None
      ,
      c.hauntFactor match
        case BombTime.HauntSlow => Some("All bombs are haunted")
        case BombTime.HauntFast => Some("All bombs are haunted (and dangerous)")
        case _                  => None
      ,
      bombClick(c.bombClick),
      wallClick(c.wallClick),
      playerClick(c.playerClick),
      Option.when(c.gentleNasty != 0)("The Walls launch bombs")
    ).flatten

  // map.c, ConfigLevelGraphics: what the pictures of the blocks hide. The blocks are free (0),
  // wall (2), chest (4), and the extras bomb, range, illness and special (6 to 9).
  private def graphics(c: LevelConfig): Vector[String] =
    val b = c.blocks
    if b.length < 10 then Vector.empty
    else
      Vector(
        Option.when(b(0) == b(2))("Walls are invisible"),
        Option.when(b(6) == b(7) && b(6) == b(8) && b(6) == b(9))("Extras all look the same"),
        Option.when(b(4) == b(2))("Some walls are blastable")
      ).flatten

  // func.c, ConfigLevelFunc: by the name of the special extra in the level file
  private val extraLines: Map[String, String] = Map(
    "air" -> "Airpump as an extra",
    "bfarter" -> "Bfarter as an extra",
    "choicebombtype" -> "Choice as an extra",
    "cloak" -> "Cloak as an extra",
    "daleif" -> "Daleif as an extra",
    "electrify" -> "Electrify as an extra",
    "farter" -> "Farter as an extra",
    "frogger" -> "Frogger as an extra",
    "ghost" -> "Ghost as an extra",
    "holyGrail" -> "The Holy Grail as an extra",
    "igniteAll" -> "Button as an extra",
    "invincible" -> "Invincibility as an extra",
    "jump" -> "Jump as an extra",
    "junkie" -> "Junkie virus as an extra",
    "kick" -> "Kick as an extra",
    "life" -> "Free life as an extra",
    "longStunned" -> "Spinner as an extra",
    "mayhem" -> "Mayhem (Kick & Run) as an extra",
    "morph" -> "Morphing as an extra",
    "multiple" -> "Random special extra",
    "phantom" -> "Phantom as an extra",
    "poison" -> "Poison as an extra",
    "rc" -> "Remote control as an extra",
    "revive" -> "Revive control as an extra",
    "snipe" -> "Snipe as an extra",
    "stop" -> "Stop as an extra",
    "sucker" -> "Sucker as an extra",
    "swapcolor" -> "Swapcolor as an extra",
    "swapposition" -> "Swapposition as an extra",
    "slow" -> "Slowdown as an extra",
    "speed" -> "Speed as an extra",
    "speed2" -> "SpeedII as an extra",
    "stunOthers" -> "Stunner as an extra",
    "teleport" -> "Teleporter as an extra",
    "through" -> "Through as an extra"
  )

  // map.c, ExtraProbString: how many of the 64 chances
  private def often(chances: Int): Option[String] =
    if chances <= 0 then None
    else if chances <= 4 then Some("scarce")
    else if chances <= 8 then Some("rare")
    else if chances <= 16 then Some("uncommon")
    else if chances <= 32 then Some("common")
    else Some("plentiful")

  private def extras(c: LevelConfig): Vector[String] =
    val special = LevelConfig.extraNames.lift(c.specialExtra).flatMap(extraLines.get)
    val p = c.extraProb
    val kinds = Vector(
      "Bomb extras are",
      "Rang extras are",
      "Infections are",
      "Special extras are",
      "Hidden bombs are"
    )
    special.toVector ++ kinds.indices.flatMap { i =>
      val chances = p(i) - (if i == 0 then 0 else p(i - 1))
      often(chances).map(word => s"${kinds(i)} $word")
    }

  /** The three boxes of a level, in the order in which the original fills them.
    *
    * @param asCompiled
    *   also the lines that the original shows by accident for the three bomb types without a name
    *   (see `pastTheTable`): to compare with the original
    */
  def apply(c: LevelConfig, asCompiled: Boolean = false): LevelInfo =
    LevelInfo(
      players(c).take(MaxLines),
      (shrinkNames.get(c.shrinkType).toVector ++ bombs(c, asCompiled) ++ graphics(c))
        .take(MaxLines),
      extras(c).take(MaxLines)
    )
