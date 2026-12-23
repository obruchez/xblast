package org.bruchez.olivier.xblast.server

import java.nio.file.{Files, Path, Paths}
import scala.jdk.CollectionConverters.*

import org.bruchez.olivier.xblast.protocol.Replay

/** Plays replay files again without a screen, and says for each one if the match goes the way the
  * file says:
  *
  * {{{
  * sbt "server/runMain org.bruchez.olivier.xblast.server.ReplayCheck assets/levels FILES..."
  * }}}
  *
  * A directory stands for the `.xbr` files in it. The exit code is 1 when a file is not right.
  */
object ReplayCheck:

  /** What is wrong with the file, or a few words about the match. */
  def check(levels: LevelSet, file: Path): Either[String, String] =
    if Files.size(file) > Replay.MaxBytes then Left("the file is too large")
    else
      for
        replay <- Replay.read(Files.readAllBytes(file))
        _ <- replay.verify(levels.get).toLeft(())
      yield
        val seconds = replay.frames / 20
        s"${replay.setup.players} players, ${replay.levels} levels, $seconds seconds"

  /** The replay files of a directory, or the file itself. */
  def files(path: Path): Vector[Path] =
    if !Files.isDirectory(path) then Vector(path)
    else
      val stream = Files.newDirectoryStream(path, "*" + ReplayStore.Extension)
      try stream.asScala.toVector.sortBy(_.getFileName.toString)
      finally stream.close()

  def main(args: Array[String]): Unit =
    if args.length < 2 then
      println("ReplayCheck LEVELS FILES...")
      sys.exit(2)
    val levels = LevelSet.read(Paths.get(args.head))
    val results = args.toVector.tail.flatMap(a => files(Paths.get(a))).map { file =>
      val result = check(levels, file)
      println(s"${file.getFileName}: ${result.fold(why => s"WRONG: $why", identity)}")
      result
    }
    println(s"${results.count(_.isRight)} of ${results.length} replays are right")
    if results.exists(_.isLeft) then sys.exit(1)
