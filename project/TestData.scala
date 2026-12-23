import java.nio.charset.StandardCharsets
import java.util.zip.CRC32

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

  def generate(target: File, levelDir: File, sweepSums: File): Seq[File] = {
    val sums = IO
      .readLines(sweepSums)
      .map(_.split(' '))
      .collect { case Array(job, _, _, _, config, start) => job -> (config, start) }
      .toMap
    val sb = new StringBuilder
    sb.append("// Written by project/TestData.scala from assets/levels and oracle/sweep.sums.\n")
    sb.append("package org.bruchez.olivier.xblast.sim\n\n")
    sb.append("/** A game of the sweep of the original, with the hashes it gave. */\n")
    sb.append("final case class ReferenceGame(\n")
    sb.append("    level: String,\n    game: String,\n    seed: Int,\n    teams: Vector[Int],\n")
    sb.append("    lives: Int,\n    configHash: String,\n    startHash: String\n)\n\n")
    sb.append("object ReferenceData:\n\n")
    sb.append("  /** The text of each level file, one character per byte. */\n")
    sb.append("  val levels: Map[String, String] = Map(\n")
    levels.foreach { name =>
      val bytes = IO.readBytes(levelDir / s"$name.xal")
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
    sb.append("  )\n")
    val file = target / "ReferenceData.scala"
    IO.write(file, sb.toString, StandardCharsets.UTF_8)
    Seq(file)
  }
}
