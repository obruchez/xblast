package org.bruchez.olivier.xblast.server

import java.nio.file.{Files, Path, Paths}

import scala.jdk.CollectionConverters.*

import org.bruchez.olivier.xblast.sim.{LevelConfig, LevelEdit}

/** The rules for a level that somebody made, on the levels of the original: the rules must not
  * refuse what the original game played for years.
  */
class LevelCorpusSuite extends munit.FunSuite:

  // the tests run in the directory of the project, or in the one of the build
  private val root: Path =
    Vector(Paths.get(""), Paths.get(".."))
      .map(_.toAbsolutePath.normalize)
      .find(path => Files.isDirectory(path.resolve("assets/levels")))
      .get

  private def texts: Vector[(String, String)] =
    val stream = Files.list(root.resolve("assets/levels"))
    try
      stream.iterator.asScala
        .filter(_.toString.endsWith(".xal"))
        .toVector
        .sortBy(_.getFileName.toString)
        .map(file =>
          file.getFileName.toString -> new String(Files.readAllBytes(file), "ISO-8859-1")
        )
    finally stream.close()

  test("the levels of the original pass the rules for a level, but for the known ones") {
    val all = texts
    assert(all.length > 1000)
    val refused = all.flatMap { (name, text) =>
      LevelEdit.problems(text).map(problem => name -> problem)
    }
    val known = refused.filter((name, _) => LevelCorpusSuite.Known(name))
    val others = refused.filterNot((name, _) => LevelCorpusSuite.Known(name))
    val byProblem = others.groupBy(_._2.replaceAll("[0-9]+", "N")).toVector.sortBy(-_._2.length)
    val summary = byProblem.map { (problem, cases) =>
      s"${cases.length} x $problem: ${cases.take(6).map(_._1).mkString(", ")}"
    }
    assertEquals(summary, Vector.empty[String])
    assertEquals(known.map(_._1).toSet, LevelCorpusSuite.Known)
  }

  test("a change of a level by the editor keeps what the game reads of the rest") {
    for (name, text) <- texts.take(200) do
      LevelConfig.parse(text).foreach { before =>
        val changed = LevelEdit.setTile(text, 7, 6, 'X')
        val after = LevelConfig.parse(changed).toOption.get
        assertEquals(after.rows(6)(7), 'X', name)
        assertEquals(after.copy(rows = before.rows), before, name)
      }
  }

object LevelCorpusSuite:

  /** the levels of the original that the rules refuse, and why it is right */
  val Known: Set[String] = Set(
    // the special bomb is a snipe bomb, which stops the original game
    "AntiGravity3.xal",
    // fewer starts than players
    "FirecrackerSurprise.xal",
    "Lab1.xal"
  )
