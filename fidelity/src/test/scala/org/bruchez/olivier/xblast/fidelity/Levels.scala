package org.bruchez.olivier.xblast.fidelity

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path, Paths}
import java.util.zip.CRC32

import scala.jdk.CollectionConverters.*

import org.bruchez.olivier.xblast.sim.LevelConfig

/** The levels and the reference results of the repository. */
object Levels:

  val levelDir: Path = Paths.get("assets", "levels")
  val goldenDir: Path = Paths.get("oracle", "golden")
  val sweepSums: Path = Paths.get("oracle", "sweep.sums")

  /** The names of all the levels, sorted. */
  def names: Vector[String] =
    val stream = Files.list(levelDir)
    try
      stream.iterator.asScala
        .map(_.getFileName.toString)
        .filter(_.endsWith(".xal"))
        .map(_.dropRight(4))
        .toVector
        .sorted
    finally stream.close()

  /** The text of a level file, one character per byte. */
  def text(name: String): String =
    new String(Files.readAllBytes(levelDir.resolve(name + ".xal")), StandardCharsets.ISO_8859_1)

  def load(name: String): LevelConfig =
    LevelConfig.parse(text(name)).fold(error => sys.error(s"$name: $error"), identity)

  /** The seed of a job of oracle/jobs.py. */
  def seed(name: String, salt: String): Int =
    val crc = new CRC32
    crc.update(s"$name/$salt".getBytes(StandardCharsets.UTF_8))
    val value = (crc.getValue & 0x7fffffffL).toInt
    if value == 0 then 1 else value

  def goldenTraces: Vector[Path] =
    val stream = Files.list(goldenDir)
    try stream.iterator.asScala.filter(_.toString.endsWith(".trace.gz")).toVector.sortBy(_.toString)
    finally stream.close()
