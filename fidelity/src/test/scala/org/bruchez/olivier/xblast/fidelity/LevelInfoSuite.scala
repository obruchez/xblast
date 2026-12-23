package org.bruchez.olivier.xblast.fidelity

import java.nio.charset.StandardCharsets.ISO_8859_1
import java.nio.file.{Files, Paths}
import org.bruchez.olivier.xblast.sim.{LevelConfig, LevelInfo}
import scala.jdk.CollectionConverters.*

/** The texts that the original shows before each level: the same in Scala, for every level
  * (oracle/info.tsv, written by oracle/info.sh).
  */
class LevelInfoSuite extends munit.FunSuite:

  private def read(name: String): LevelConfig =
    val file = Seq("assets", "oracle")
      .map(Paths.get(_, "levels", s"$name.xal"))
      .find(Files.exists(_))
      .getOrElse(fail(s"no file for the level $name"))
    LevelConfig
      .parse(new String(Files.readAllBytes(file), ISO_8859_1))
      .fold(error => fail(s"$name: $error"), identity)

  private def line(name: String, info: LevelInfo): String =
    (name +: Vector(info.player, info.level, info.extra).map(_.mkString("|"))).mkString("\t")

  test("the texts before each level: the same as the original") {
    val lines =
      Files.readAllLines(Paths.get("oracle", "info.tsv"), ISO_8859_1).asScala.toVector
    var cleaner = Vector.empty[String]
    val problems = lines.flatMap { expected =>
      val name = expected.takeWhile(_ != '\t')
      val config = read(name)
      // as the original is compiled: with the lines that it shows by accident
      val actual = line(name, LevelInfo(config, asCompiled = true))
      if line(name, LevelInfo(config)) != actual then cleaner :+= name
      if actual == expected then None else Some(s"original: $expected\nhere:     $actual")
    }
    assertEquals(problems.take(5).mkString("\n"), "")
    assertEquals(problems.length, 0)
    // the 1188 levels of the original and the test levels
    assertEquals(lines.length, 1290)
    // without the accident, the texts differ for 25 test levels and one level of the original
    assertEquals(cleaner.length, 26)
    assertEquals(
      cleaner.filter(name => Files.exists(Paths.get("assets", "levels", s"$name.xal"))),
      Vector("anti_gravity2")
    )
    // the test means something: many different lines, and boxes that are full
    assert(lines.flatMap(_.split("[\t|]").drop(1)).distinct.length > 100)
    assert(lines.exists(_.split('\t').lift(2).exists(_.count(_ == '|') == 6)))
  }
