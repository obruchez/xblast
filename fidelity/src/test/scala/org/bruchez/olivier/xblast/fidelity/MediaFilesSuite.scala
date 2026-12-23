package org.bruchez.olivier.xblast.fidelity

import java.nio.file.{Files, Paths}
import org.bruchez.olivier.xblast.media.MediaCheck
import scala.jdk.CollectionConverters.*

/** All the image files of the original, read and coloured in Scala: the same sizes and the same
  * pixels as the original gives (oracle/media.sums, written by oracle/media.sh).
  */
class MediaFilesSuite extends munit.FunSuite:

  test("all the image files: the same pixels as the original") {
    val lines = Files.readAllLines(Paths.get("oracle", "media.sums")).asScala.toVector
    val problems = lines.flatMap { expected =>
      val fields = expected.split(' ')
      val (kind, dir, name) = (fields(0), fields(1), fields(2))
      val bytes = Files.readAllBytes(Paths.get("assets", dir, s"$name.$kind"))
      val actual = MediaCheck.line(kind, dir, name, bytes)
      if actual == expected then None else Some(s"original: $expected\nhere:     $actual")
    }
    assertEquals(problems.take(5).mkString("\n"), "")
    // 270 ppm, 700 pbm and 625 epm files; the original cannot read one of them
    assertEquals(lines.length, 1595)
    assertEquals(lines.count(_.endsWith(" FAIL")), 1)
  }

  test("every image file of assets/image is in the list") {
    val listed = Files
      .readAllLines(Paths.get("oracle", "media.sums"))
      .asScala
      .map { line =>
        val fields = line.split(' ')
        s"${fields(1)}/${fields(2)}.${fields(0)}"
      }
      .toSet
    val stream = Files.walk(Paths.get("assets", "image"))
    val files =
      try
        stream.iterator.asScala
          .filter(Files.isRegularFile(_))
          .map(p => Paths.get("assets").relativize(p).toString.replace('\\', '/'))
          .toSet
      finally stream.close()
    assertEquals(files -- listed, Set.empty[String])
    assertEquals(listed -- files, Set.empty[String])
  }

  test("the shapes of the players: those that have all their files") {
    val stream = Files.list(Paths.get("assets", "image", "sprite"))
    val names =
      try stream.iterator.asScala.map(_.getFileName.toString).toVector
      finally stream.close()
    // 31 pictures per shape, each with its mask
    val complete = names
      .filter(_.contains("_"))
      .groupBy(_.takeWhile(_ != '_'))
      .collect { case (shape, files) if files.length == 62 => shape }
      .toSet
    assertEquals(org.bruchez.olivier.xblast.media.PlayerLook.Shapes.toSet, complete)
  }
