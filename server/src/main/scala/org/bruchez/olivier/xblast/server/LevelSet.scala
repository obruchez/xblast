package org.bruchez.olivier.xblast.server

import java.nio.charset.StandardCharsets.ISO_8859_1
import java.nio.file.{Files, Path}
import scala.jdk.CollectionConverters.*

import org.bruchez.olivier.xblast.protocol.LevelFile

/** The levels that the server can play: only those that can be read.
  *
  * @param files
  *   the level files, by name
  */
final class LevelSet(files: Map[String, LevelFile]):
  import LevelSet.*

  private val known: Vector[Known] = files.values.toVector
    .sortBy(_.name)
    .flatMap { file =>
      file.config.toOption.map(c => Known(file, c.gameMode, c.startPositions.length))
    }

  def size: Int = known.length

  def get(name: String): Option[LevelFile] = files.get(name).filter(_.config.isRight)

  /** The levels that say that they are for this number of players, with or without teams, and that
    * have a place for each player.
    */
  def suitable(players: Int, teams: Boolean): Vector[String] =
    val mode = (1 << (players - 1)) | (if teams then TeamMode else SingleMode)
    known.filter(k => (k.gameMode & mode) == mode && k.positions >= players).map(_.file.name)

  /** One of these levels.
    *
    * @param random
    *   any number
    */
  def choose(players: Int, teams: Boolean, random: Int): Option[String] =
    val all = suitable(players, teams)
    if all.isEmpty then None else Some(all(((random % all.length) + all.length) % all.length))

object LevelSet:

  /** The level files of a directory: `NAME.xal` is the level `NAME`. */
  def read(directory: Path): LevelSet =
    val stream = Files.newDirectoryStream(directory, "*.xal")
    try
      new LevelSet(stream.asScala.map { path =>
        val name = path.getFileName.toString.stripSuffix(".xal")
        // one character per byte, like in the original
        name -> new LevelFile(name, new String(Files.readAllBytes(path), ISO_8859_1))
      }.toMap)
    finally stream.close()

  private final case class Known(file: LevelFile, gameMode: Int, positions: Int)

  /** [info] gameMode: the letters S (single players) and T (teams) of "R23456STDL" */
  val SingleMode: Int = 1 << 6
  val TeamMode: Int = 1 << 7
