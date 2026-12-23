package org.bruchez.olivier.xblast.fidelity

import java.nio.file.Files

import scala.jdk.CollectionConverters.*

import org.bruchez.olivier.xblast.sim.{Game, GameSetup, StateBuffer}

/** The start of a level: what the level file says, and the state before the first frame. */
class LevelStartSuite extends munit.FunSuite:

  override val munitTimeout = scala.concurrent.duration.Duration(10, "min")

  /** The first difference between two lists of values, with the name of the field. */
  private def firstDifference(
      schema: Vector[(String, Int)],
      expected: Array[Int],
      actual: Array[Int]
  ): Option[String] =
    val n = math.min(expected.length, actual.length)
    (0 until n).find(i => expected(i) != actual(i)) match
      case Some(i) =>
        Some(s"${Trace.fieldAt(schema, i)}: original ${expected(i)}, here ${actual(i)}")
      case None if expected.length != actual.length =>
        Some(s"length: original ${expected.length}, here ${actual.length}")
      case None => None

  test("the 36 reference traces: level configuration and state before the first frame") {
    val traces = Levels.goldenTraces
    assertEquals(traces.length, 36)
    val problems = traces.flatMap { path =>
      val trace = Trace.read(path)
      val level = Levels.load(trace.level)
      val game = new Game(level, GameSetup(trace.teams, trace.lives), trace.seed)
      val name = path.getFileName.toString
      firstDifference(trace.configSchema, trace.config.values.get, level.dump)
        .map(d => s"$name config $d") ++
        firstDifference(trace.schema, trace.start.values.get, game.state.toArray)
          .map(d => s"$name start $d")
    }
    assertEquals(problems, Vector.empty[String])
  }

  test("all the levels, five games each: same hashes as the sweep of the original") {
    // the five games of oracle/jobs.py: name, teams, lives
    val games = Vector(
      ("r2", Vector(0, 0), 1),
      ("b4", Vector(0, 0, 0, 0), 2),
      ("t6", Vector(1, 1, 2, 2, 3, 3), 3),
      ("w3", Vector(0, 0, 0), 3),
      ("k5", Vector(0, 0, 0, 0, 0), 2)
    )
    val expected = Files
      .readAllLines(Levels.sweepSums)
      .asScala
      .map(_.split(' '))
      .collect { case Array(job, _, _, _, config, start, _, _) => job -> (config, start) }
      .toMap
    val names = Levels.names
    assertEquals(names.length, 1188 + 102)
    var compared = 0
    val problems = Vector.newBuilder[String]
    for name <- names do
      val level = Levels.load(name)
      val configHash = StateBuffer.hex(StateBuffer.hash(level.dump))
      for (game, teams, lives) <- games do
        expected.get(s"$name.$game").foreach { (config, start) =>
          compared += 1
          if config != configHash then problems += s"$name.$game config"
          else
            val state = new Game(level, GameSetup(teams, lives), Levels.seed(name, game)).state
            if StateBuffer.hex(state.hash) != start then problems += s"$name.$game start"
        }
    val list = problems.result()
    assertEquals(list.take(20), Vector.empty[String], s"${list.length} of $compared games differ")
    // a few games of the sweep crash in the original (its bots), so they have no hashes
    assertEquals(compared, expected.size)
    assert(compared > 6400)
  }
