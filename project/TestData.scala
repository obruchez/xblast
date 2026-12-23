import java.io.{ByteArrayOutputStream, FileInputStream}
import java.nio.{ByteBuffer, ByteOrder}
import java.nio.charset.StandardCharsets
import java.util.zip.{CRC32, GZIPInputStream}

import sbt._

/** Writes a few levels and their reference hashes as Scala code, so that the tests of the
  * simulation also run in JavaScript, where there are no files.
  */
object TestData {

  /** The levels of the reference traces (oracle/jobs.py). */
  val levels: Seq[String] = Seq(
    "TheAllSeeingBombs",
    "woiii",
    "aqua",
    "Dexpot17",
    "ClosetPsycho",
    "liferace",
    "FallingDown",
    "Morphissimo",
    "LaBiblio3",
    "VousAvezDitFromage",
    "AntiGravity3",
    "ChristineSCages",
    "Fartmania",
    "GHB",
    "MindGames",
    "Blitz"
  )

  /** The four games of the sweep: name, teams, lives. */
  private val games = Seq(
    ("r2", Seq(0, 0), 1),
    ("b4", Seq(0, 0, 0, 0), 2),
    ("t6", Seq(1, 1, 2, 2, 3, 3), 3),
    ("w3", Seq(0, 0, 0), 3)
  )

  /** The seed of a job of oracle/jobs.py. */
  private def seed(name: String, salt: String): Int = {
    val crc = new CRC32
    crc.update(s"$name/$salt".getBytes(StandardCharsets.UTF_8))
    val value = (crc.getValue & 0x7fffffffL).toInt
    if (value == 0) 1 else value
  }

  private def literal(text: String): String = {
    val sb = new StringBuilder("\"")
    text.foreach {
      case '"'                     => sb.append("\\\"")
      case '\\'                    => sb.append("\\\\")
      case '\n'                    => sb.append("\\n")
      case '\r'                    => sb.append("\\r")
      case '\t'                    => sb.append("\\t")
      case c if c < ' ' || c > '~' => sb.append(f"\\u${c.toInt}%04x")
      case c                       => sb.append(c)
    }
    sb.append("\"").toString
  }

  /** A reference trace (oracle/README.md), reduced to what a replay needs. */
  private case class Replay(
      level: String,
      seed: Int,
      teams: Seq[Int],
      lives: Int,
      actions: String,
      checks: Long,
      lastTeam: Int,
      endHash: Long,
      dropped: Seq[Int],
      storedHash: Long,
      recLives: Boolean,
      botSeed: Option[Int]
  )

  /** How often a replay compares the state with the original: every 16th frame. */
  private val checkEvery = 16

  private def readReplay(file: File): Replay = {
    val in = new GZIPInputStream(new FileInputStream(file))
    val bytes =
      try {
        val out = new ByteArrayOutputStream
        val chunk = new Array[Byte](65536)
        var n = in.read(chunk)
        while (n >= 0) {
          out.write(chunk, 0, n)
          n = in.read(chunk)
        }
        out.toByteArray
      } finally in.close()
    val buf = ByteBuffer.wrap(bytes).order(ByteOrder.LITTLE_ENDIAN)
    buf.position(8)
    val headerBytes = new Array[Byte](buf.getInt())
    buf.get(headerBytes)
    val header = new String(headerBytes, StandardCharsets.ISO_8859_1).linesIterator
      .filter(_.contains("="))
      .map { line =>
        val eq = line.indexOf('=')
        line.substring(0, eq) -> line.substring(eq + 1)
      }
      .toMap
    val full = header.get("full").contains("1")
    def state(withValues: Boolean): Long = {
      val hash = buf.getLong()
      val count = buf.getInt()
      if (withValues) buf.position(buf.position() + 4 * count)
      hash
    }
    val players = header("players").toInt
    val teamText = header.getOrElse("teams", "")
    val teams = (0 until players).map { i =>
      if (i < teamText.length && teamText.charAt(i) >= '1' && teamText.charAt(i) <= '3')
        teamText.charAt(i) - '0'
      else 0
    }
    val actions = new StringBuilder
    var checks = 0L
    var lastTeam = 0
    var endHash = 0L
    var storedHash = 0L
    while (buf.hasRemaining) {
      val kind = buf.get().toChar
      val time = buf.getInt()
      kind match {
        case 'C' => state(withValues = true)
        case 'S' => state(full)
        case 'F' =>
          val n = buf.get() & 0xff
          (0 until n).foreach(_ => actions.append(f"${buf.get() & 0xff}%02x"))
          val hash = state(full)
          if (time % checkEvery == 0) checks = checks * 31 + hash
        case 'D' =>
          // what the screen shows after the frame
          val hash = state(full)
          if (time % checkEvery == 0) checks = checks * 31 + hash
        case 'E' =>
          lastTeam = buf.getInt()
          endHash = state(full)
        case 'R' =>
          buf.getInt()
          storedHash = state(full)
        case other => sys.error(s"$file: unknown record '$other'")
      }
    }
    Replay(
      header("level"),
      java.lang.Long.parseLong(header("seed")).toInt,
      teams,
      header("lives").toInt,
      actions.toString,
      checks,
      lastTeam,
      endHash,
      header.getOrElse("dropped", "").split(',').toSeq.filter(_.nonEmpty).map(_.toInt),
      storedHash,
      header.get("reclives").contains("1"),
      if (header.get("input").contains("bots"))
        Some(java.lang.Long.parseLong(header("inputseed")).toInt)
      else None
    )
  }

  private def replayCode(name: String, r: Replay): String = {
    // a string of a class file holds 65535 bytes at most
    val pieces = r.actions.grouped(30000).map(literal).mkString("Vector(", ", ", ").mkString")
    s"ReferenceReplay(${literal(name)}, ${literal(r.level)}, " +
      s"${r.seed}, Vector(${r.teams.mkString(", ")}), ${r.lives}, ${r.checks}L, ${r.lastTeam}, " +
      s"${r.endHash}L, Vector(${r.dropped.mkString(", ")}), ${r.storedHash}L, ${r.recLives}, " +
      s"${r.botSeed}, $pieces)"
  }

  def generate(
      target: File,
      levelDirs: Seq[File],
      sweepSums: File,
      goldenDir: File,
      goldenSeriesDir: File
  ): Seq[File] = {
    // the games of several levels: X.trace.gz, X+1.trace.gz...
    val seriesFiles = IO.listFiles(goldenSeriesDir).filter(_.getName.endsWith(".trace.gz"))
    val series = seriesFiles
      .map(_.getName.stripSuffix(".trace.gz"))
      .filterNot(_.contains("+"))
      .sorted
      .map { stem =>
        (Iterator(stem) ++ Iterator.from(1).map(i => s"$stem+$i"))
          .map(name => name -> goldenSeriesDir / s"$name.trace.gz")
          .takeWhile(_._2.exists)
          .map { case (name, file) => name -> readReplay(file) }
          .toVector
      }
      .toVector
    val allLevels = (levels ++ series.flatten.map(_._2.level)).distinct
    val sums = IO
      .readLines(sweepSums)
      .map(_.split(' '))
      .collect { case Array(job, _, _, _, config, start, _, _) => job -> (config, start) }
      .toMap
    val sb = new StringBuilder
    sb.append("// Written by project/TestData.scala from assets/levels and oracle/sweep.sums.\n")
    sb.append("package org.bruchez.olivier.xblast.sim\n\n")
    sb.append("/** A game of the sweep of the original, with the hashes it gave. */\n")
    sb.append("final case class ReferenceGame(\n")
    sb.append("    level: String,\n    game: String,\n    seed: Int,\n    teams: Vector[Int],\n")
    sb.append("    lives: Int,\n    configHash: String,\n    startHash: String\n)\n\n")
    sb.append(
      "/** A reference game of oracle/golden: the keys of the players at every frame (two\n"
    )
    sb.append("  * hexadecimal digits per player), and what the original gave.\n  */\n")
    sb.append("final case class ReferenceReplay(\n")
    sb.append("    name: String,\n    level: String,\n    seed: Int,\n    teams: Vector[Int],\n")
    sb.append("    lives: Int,\n    checks: Long,\n    lastTeam: Int,\n    endHash: Long,\n")
    sb.append("    dropped: Vector[Int],\n    storedHash: Long,\n    recLives: Boolean,\n")
    sb.append("    botSeed: Option[Int],\n")
    sb.append("    actions: String\n)\n\n")
    sb.append("object ReferenceData:\n\n")
    sb.append("  /** The text of each level file, one character per byte. */\n")
    sb.append("  val levels: Map[String, String] = Map(\n")
    allLevels.foreach { name =>
      val file =
        levelDirs.map(_ / s"$name.xal").find(_.exists).getOrElse(sys.error(s"no level $name"))
      val bytes = IO.readBytes(file)
      val text = new String(bytes, StandardCharsets.ISO_8859_1)
      sb.append(s"    ${literal(name)} -> ${literal(text)},\n")
    }
    sb.append("  )\n\n")
    sb.append("  val games: Vector[ReferenceGame] = Vector(\n")
    for {
      name <- levels
      (game, teams, lives) <- games
      (config, start) <- sums.get(s"$name.$game")
    } sb.append(
      s"    ReferenceGame(${literal(name)}, ${literal(game)}, ${seed(name, game)}, " +
        s"Vector(${teams.mkString(", ")}), $lives, ${literal(config)}, ${literal(start)}),\n"
    )
    sb.append("  )\n\n")
    sb.append(
      s"  /** A replay compares the state with the original every ${checkEvery}th frame. */\n"
    )
    sb.append(s"  val checkEvery = $checkEvery\n\n")
    sb.append("  val replays: Vector[ReferenceReplay] = Vector(\n")
    IO.listFiles(goldenDir).filter(_.getName.endsWith(".trace.gz")).sortBy(_.getName).foreach { f =>
      sb.append(s"    ${replayCode(f.getName.stripSuffix(".trace.gz"), readReplay(f))},\n")
    }
    sb.append("  )\n\n")
    sb.append("  /** Games of several levels (oracle/golden-series): their levels, in order. */\n")
    sb.append("  val series: Vector[Vector[ReferenceReplay]] = Vector(\n")
    series.foreach { levelsOfGame =>
      sb.append("    Vector(\n")
      levelsOfGame.foreach { case (name, r) => sb.append(s"      ${replayCode(name, r)},\n") }
      sb.append("    ),\n")
    }
    sb.append("  )\n")
    val file = target / "ReferenceData.scala"
    IO.write(file, sb.toString, StandardCharsets.UTF_8)
    Seq(file)
  }
}
