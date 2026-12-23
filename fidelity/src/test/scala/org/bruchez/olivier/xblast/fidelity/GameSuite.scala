package org.bruchez.olivier.xblast.fidelity

import java.nio.file.{Files, Path, Paths}

import scala.jdk.CollectionConverters.*
import scala.util.control.NonFatal

import org.bruchez.olivier.xblast.sim.{Game, GameSetup}

/** Whole games: the same keys as in a trace of the original must give the same state after each
  * frame.
  */
class GameSuite extends munit.FunSuite:

  override val munitTimeout = scala.concurrent.duration.Duration(60, "min")

  /** Plays a trace again. Gives the first difference, if there is one. */
  private def replay(path: Path): Option[String] = replay(path, None)._1

  /** Plays a game of several levels again: the traces of its levels, in order. */
  private def replaySeries(paths: Vector[Path]): Option[String] =
    var previous: Option[Game] = None
    var problem: Option[String] = None
    val it = paths.iterator
    while problem.isEmpty && it.hasNext do
      val (result, game) = replay(it.next(), previous)
      problem = result
      previous = Some(game)
    problem

  /** Plays the trace of one level again, after the level `previous` if there is one. */
  private def replay(path: Path, previous: Option[Game]): (Option[String], Game) =
    val trace = Trace.read(path)
    val name = path.getFileName.toString
    val level = Levels.load(trace.level)
    val game = previous match
      case Some(before) =>
        trace.dropped.foreach(before.drop)
        before.next(level, trace.seed)
      case None =>
        val setup = GameSetup(trace.teams, trace.lives, useRecLives = trace.useRecLives)
        new Game(level, setup, trace.seed)
    val total = trace.frames.length

    def compare(where: String, expected: TraceState): Option[String] =
      val state = game.state
      expected.values match
        case Some(values) =>
          val actual = state.toArray
          val n = math.min(values.length, actual.length)
          (0 until n).find(i => values(i) != actual(i)) match
            case Some(i) =>
              val field = Trace.fieldAt(trace.schema, i)
              Some(s"$name $where: $field: original ${values(i)}, here ${actual(i)}")
            case None if values.length != actual.length =>
              Some(s"$name $where: length: original ${values.length}, here ${actual.length}")
            case None => None
        case None =>
          if state.hash == expected.hash then None else Some(s"$name $where: hash")

    val result = try
      var problem = compare("start", trace.start)
      var i = 0
      while problem.isEmpty && i < total do
        val frame = trace.frames(i)
        game.step(frame.actions.toIndexedSeq.map(_ & 0xff))
        problem = compare(s"frame ${frame.gameTime} of $total", frame.state)
        i += 1
      if problem.isEmpty then
        val maxFrames = trace.header.get("maxframes").map(_.toInt)
        if !game.finished && !maxFrames.contains(total) then
          problem = Some(s"$name: the game is not finished after $total frames")
        else
          val lastTeam = game.result()
          if lastTeam != trace.lastTeam then
            problem = Some(s"$name: winning team: original ${trace.lastTeam}, here $lastTeam")
          else problem = compare("end", trace.end)
      if problem.isEmpty then
        trace.stored.foreach { (team, state) =>
          val stored = game.storeResult()
          if stored != team then
            problem = Some(s"$name: winning team, second time: original $team, here $stored")
          else problem = compare("stored result", state)
        }
      problem
    catch case NonFatal(e) => Some(s"$name frame ${game.gameTime} of $total: $e")
    (result, game)

  test("the 32 reference traces: the same state after each frame") {
    val traces = Levels.goldenTraces
    assertEquals(traces.length, 32)
    val problems = traces.flatMap(replay)
    assertEquals(problems, Vector.empty[String], s"${problems.length} of 32 traces differ")
    // the traces are whole games, from 176 to 2132 frames
    assert(traces.map(Trace.read(_).frames.length).sum > 25000)
  }

  // a game of several levels: XBLAST_SERIES names the trace of its first level
  test("one series: the same state after each frame of each level") {
    val first = sys.env.get("XBLAST_SERIES").map(Paths.get(_))
    assume(first.isDefined, "XBLAST_SERIES is not set")
    val stem = first.get.toString.stripSuffix(".trace")
    val paths = first.get +: Iterator
      .from(1)
      .map(i => Paths.get(s"$stem+$i.trace"))
      .takeWhile(Files.exists(_))
      .toVector
    assertEquals(replaySeries(paths), None)
  }

  /** The traces of a directory, as games of several levels: X.trace, X+1.trace, X+2.trace... */
  private def seriesIn(dir: Path, suffix: String): Vector[Vector[Path]] =
    val stream = Files.list(dir)
    val files =
      try stream.iterator.asScala.map(_.getFileName.toString).filter(_.endsWith(suffix)).toVector
      finally stream.close()
    files
      .map(_.stripSuffix(suffix))
      .filterNot(_.contains("+"))
      .sorted
      .map { stem =>
        dir.resolve(stem + suffix) +: Iterator
          .from(1)
          .map(i => dir.resolve(s"$stem+$i$suffix"))
          .takeWhile(Files.exists(_))
          .toVector
      }

  test("the 3 reference games of four levels: the same state after each frame") {
    val series = seriesIn(Levels.goldenSeriesDir, ".trace.gz")
    assertEquals(series.map(_.length), Vector(4, 4, 4))
    assertEquals(series.flatMap(replaySeries), Vector.empty[String])
  }

  // the traces of oracle/series.sh, when XBLAST_SERIES_DIR says where they are
  private val seriesDir = sys.env.get("XBLAST_SERIES_DIR").map(Paths.get(_))

  test("the games of six levels: the same hash after each frame") {
    assume(seriesDir.isDefined, "XBLAST_SERIES_DIR is not set")
    val series = seriesIn(seriesDir.get, ".trace")
    val problems = series.asJava.parallelStream().map(replaySeries).toList.asScala.toVector.flatten
    val report = Paths.get("target", "series-problems.txt")
    Files.createDirectories(report.getParent)
    Files.write(report, problems.asJava)
    assertEquals(problems.length, 0, s"of ${series.length} games differ, see $report")
    // 300 games of six levels; a level that crashes in the original ends its game
    assert(series.map(_.length).sum > 1750)
  }

  // to look at one game: XBLAST_TRACE names a trace, with all the values if possible
  test("one trace: the same state after each frame") {
    val path = sys.env.get("XBLAST_TRACE").map(Paths.get(_))
    assume(path.isDefined, "XBLAST_TRACE is not set")
    assertEquals(replay(path.get), None)
  }

  // the traces of oracle/sweep.sh are too big for the repository: this test runs when
  // XBLAST_SWEEP_DIR says where they are
  private val sweepDir = sys.env.get("XBLAST_SWEEP_DIR").map(Paths.get(_))

  test("the sweep of all the levels: the same hash after each frame") {
    assume(sweepDir.isDefined, "XBLAST_SWEEP_DIR is not set")
    val stream = Files.list(sweepDir.get)
    val traces =
      try stream.iterator.asScala.filter(_.toString.endsWith(".trace")).toVector.sortBy(_.toString)
      finally stream.close()
    val problems = traces.asJava
      .parallelStream()
      .map { path =>
        try replay(path)
        catch case NonFatal(e) => Some(s"${path.getFileName}: cannot read the trace: $e")
      }
      .toList
      .asScala
      .toVector
      .flatten
    val report = Paths.get("target", "sweep-problems.txt")
    Files.createDirectories(report.getParent)
    Files.write(report, problems.asJava)
    assertEquals(problems.length, 0, s"of ${traces.length} games differ, see $report")
    // five games on each of the 1290 levels; a few crash in the original (its bots) and leave
    // no trace
    assert(traces.length > 6400)
  }
