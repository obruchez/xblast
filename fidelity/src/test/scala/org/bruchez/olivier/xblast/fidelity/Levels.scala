package org.bruchez.olivier.xblast.fidelity

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path, Paths}
import java.util.zip.CRC32

import scala.jdk.CollectionConverters.*

import org.bruchez.olivier.xblast.sim.LevelConfig

/** The levels and the reference results of the repository. */
object Levels:

  /** The 1188 original levels, and the test levels of oracle/testlevels.py. */
  val levelDirs: Vector[Path] = Vector(Paths.get("assets", "levels"), Paths.get("oracle", "levels"))
  val goldenDir: Path = Paths.get("oracle", "golden")
  val goldenSeriesDir: Path = Paths.get("oracle", "golden-series")
  val sweepSums: Path = Paths.get("oracle", "sweep.sums")

  /** The names of all the levels, sorted. */
  def names: Vector[String] =
    levelDirs.flatMap { dir =>
      val stream = Files.list(dir)
      try
        stream.iterator.asScala
          .map(_.getFileName.toString)
          .filter(_.endsWith(".xal"))
          .map(_.dropRight(4))
          .toVector
      finally stream.close()
    }.sorted

  /** The text of a level file, one character per byte. */
  def text(name: String): String =
    val path = levelDirs.map(_.resolve(name + ".xal")).find(Files.exists(_))
    new String(
      Files.readAllBytes(path.getOrElse(sys.error(s"no level $name"))),
      StandardCharsets.ISO_8859_1
    )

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
