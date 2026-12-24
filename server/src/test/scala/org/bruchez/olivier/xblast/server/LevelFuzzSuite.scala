package org.bruchez.olivier.xblast.server

import scala.util.Random

import org.bruchez.olivier.xblast.protocol.{LevelFile, MatchHost, MatchPhase, MatchSetup, MatchView}
import org.bruchez.olivier.xblast.protocol.Protocol
import org.bruchez.olivier.xblast.sim.{LevelConfig, LevelEdit}

/** Levels that nobody would make, with the largest numbers that the rules for a level allow: the
  * game must play them without a failure, on the server and in a client. A level of a player runs
  * on the server.
  */
class LevelFuzzSuite extends munit.FunSuite:

  // some hundred matches: more than the usual time of a test
  override val munitTimeout: scala.concurrent.duration.Duration =
    scala.concurrent.duration.Duration(if count > 200 then 24 * 60 else 5, "min")

  // XBLAST_FUZZ: how many levels (200); XBLAST_FUZZ_FROM: the first seed (0). For a long run.
  private def count: Int = sys.env.get("XBLAST_FUZZ").flatMap(_.toIntOption).getOrElse(200)
  private def from: Int = sys.env.get("XBLAST_FUZZ_FROM").flatMap(_.toIntOption).getOrElse(0)

  private val tiles = "____XXXBRbrsqevV"

  private def pick[A](random: Random, values: Seq[A]): A = values(random.nextInt(values.length))

  /** A level that passes the rules, from a seed. */
  private def level(seed: Int): String =
    val random = new Random(seed)
    var text = LevelEdit.Empty
    def set(section: String, key: String, value: String): Unit =
      text = LevelEdit.set(text, section, key, value)
    // the map: sometimes without its walls around
    val open = random.nextInt(4) == 0
    for y <- 0 until 13; x <- 0 until 15 do
      val border = x == 0 || y == 0 || x == 14 || y == 12
      if !border || open then text = LevelEdit.setTile(text, x, y, pick(random, tiles))
    for player <- 0 until 6 do
      text = LevelEdit.setStart(text, player, 1 + random.nextInt(13), 1 + random.nextInt(11))
    set("shrink", "type", pick(random, LevelConfig.shrinkTable.words))
    set("func", "extra", pick(random, LevelConfig.extraNames))
    set("func", "key", pick(random, LevelConfig.keyNames))
    val types = LevelConfig.bombTypeTable.words.filter(t => t != "snipe" && t != "default")
    set("bombs", "default", pick(random, types))
    set("bombs", "special", pick(random, types))
    set("bombs", "hidden", pick(random, types.filter(t => t != "row" && t != "column")))
    set("bombs", "fuseTime", pick(random, LevelConfig.fuseTimeTable.words))
    set("bombs", "direction", pick(random, LevelConfig.bombDirTable.words))
    for key <- Vector("bombClick", "wallClick", "playerClick") do
      set("bombs", key, pick(random, LevelConfig.bombClickNames))
    set("map", "extraDistribution", pick(random, LevelConfig.distribExtraTable.words))
    // the numbers: often at one of their limits
    for (section, key, low, high) <- LevelEdit.Numbers if !section.startsWith("scramble") do
      val number = random.nextInt(4) match
        case 0 => low
        case 1 => high
        case _ => low + random.nextInt(high - low + 1)
      if random.nextInt(3) != 0 then set(section, key, number.toString)
    text

  /** Plays a match of one player who presses keys and three bots, and gives what went wrong. */
  private def play(seed: Int): Option[String] =
    val text = level(seed)
    LevelEdit.problems(text).headOption.map(problem => s"not a level: $problem").orElse {
      val own = new LevelFile(Protocol.OwnLevel, text)
      val setup = MatchSetup(
        Vector("Ann", "Olli", "Norbert", "Pasi"),
        Vector.fill(4)(0),
        Vector(false, true, true, true),
        lives = 2,
        wins = 1
      )
      val host = new MatchHost(
        setup,
        name => Option.when(name == own.name)(own),
        i => (own.name, seed + i),
        seed,
        Vector(own)
      )
      val view = new MatchView(_ => None)
      val keys = new Random(seed)
      try
        view.receive(org.bruchez.olivier.xblast.protocol.ServerMessage.MatchStart(setup, 0))
        host.start().foreach(view.receive)
        var ticks = 0
        // a level can last 3 minutes: three levels at most here
        while host.phase != MatchPhase.Over && ticks < 12000 do
          ticks += 1
          if keys.nextInt(3) == 0 then
            host.input(0, if keys.nextBoolean() then 0x08 else 1 + keys.nextInt(6))
          host.tick().foreach(view.receive)
        view.problem.map(problem => s"the client: $problem")
      catch case e: Exception => Some(s"$e at ${e.getStackTrace.take(3).mkString(" < ")}")
    }

  test("levels at the limits of the rules are played without a failure") {
    val started = System.nanoTime()
    val failures =
      (from until from + count).flatMap(seed => play(seed).map(problem => s"seed $seed: $problem"))
    val seconds = (System.nanoTime() - started) / 1e9
    val kinds = failures.groupBy(_.dropWhile(_ != ':').take(90)).toVector.sortBy(-_._2.length)
    val summary = kinds.map((_, cases) => s"${cases.length} x ${cases.head}")
    assertEquals(summary, Vector.empty[String])
    if count <= 200 then assert(seconds < 120, s"$seconds seconds")
    else println(s"$count levels from the seed $from: no failure, $seconds seconds")
  }
