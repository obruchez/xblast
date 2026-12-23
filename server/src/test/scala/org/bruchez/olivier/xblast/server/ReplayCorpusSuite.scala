package org.bruchez.olivier.xblast.server

import java.nio.file.{Files, Path, Paths}

/** Real matches, kept as replay files in `replays/`: each of them must still be played the same
  * way, with the level files of `assets/levels`. A replay that fails here means that the rules
  * changed: they need a new version.
  */
class ReplayCorpusSuite extends munit.FunSuite:

  // the tests run in the directory of the project, or in the one of the build
  private val root: Path =
    Vector(Paths.get(""), Paths.get(".."))
      .map(_.toAbsolutePath.normalize)
      .find { path =>
        Files.isDirectory(path.resolve("assets/levels"))
      }
      .get

  private lazy val levels = LevelSet.read(root.resolve("assets/levels"))

  test("the replays of real matches are still played the same way") {
    val files = ReplayCheck.files(root.resolve("replays"))
    assert(files.nonEmpty)
    for file <- files do
      val result = ReplayCheck.check(levels, file)
      assert(result.isRight, s"${file.getFileName}: $result")
  }

  test("a replay file that was changed is found out") {
    val file = ReplayCheck.files(root.resolve("replays")).head
    val bytes = Files.readAllBytes(file)
    val directory = Files.createTempDirectory("xblast-check")
    // the last key of the match
    val changed = bytes.clone()
    val at = changed.lastIndexWhere(_ == 0x08)
    changed(at) = 0
    val wrong = directory.resolve("AAAAAAAAAA.xbr")
    Files.write(wrong, changed)
    assert(ReplayCheck.check(levels, wrong).isLeft)
    Files.write(directory.resolve("BBBBBBBBBB.xbr"), bytes.dropRight(3))
    Files.write(directory.resolve("notes.txt"), bytes)
    assertEquals(
      ReplayCheck.files(directory).map(_.getFileName.toString),
      Vector("AAAAAAAAAA.xbr", "BBBBBBBBBB.xbr")
    )
    assertEquals(
      ReplayCheck.check(levels, directory.resolve("BBBBBBBBBB.xbr")),
      Left("the file is cut")
    )
  }
