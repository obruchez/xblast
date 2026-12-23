package org.bruchez.olivier.xblast.server

import java.nio.file.{Files, Path}
import java.nio.file.attribute.FileTime
import scala.jdk.CollectionConverters.*

import org.bruchez.olivier.xblast.protocol.*

class ReplayStoreSuite extends munit.FunSuite:

  private val setup = MatchSetup(Vector("Ann", "Bob"), Vector(0, 0), Vector(false, false), 3, 3)
  private def replay(seed: Int): Replay =
    Replay(1, setup, Vector(ServerMessage.LevelStart(0, "aqua", 5L, seed)))

  private def names(directory: Path): Set[String] =
    val stream = Files.newDirectoryStream(directory)
    try stream.asScala.map(_.getFileName.toString).toSet
    finally stream.close()

  test("a replay is kept as a file and read again; the oldest ones go away") {
    val directory = Files.createTempDirectory("xblast-replays").resolve("sub")
    val store = new ReplayStore(directory, max = 3)
    val ids = Vector("AAAAAAAAAA", "BBBBBBBBBB", "CCCCCCCCCC", "DDDDDDDDDD", "EEEEEEEEEE")
    for (id, i) <- ids.zipWithIndex do
      store.save(id, replay(i))
      store.flush()
      // the files have their time: the oldest must be known
      val file = directory.resolve(id + ".xbr")
      if Files.exists(file) then
        Files.setLastModifiedTime(file, FileTime.fromMillis(1000000L * (i + 1)))
    store.save("FFFFFFFFFF", replay(9))
    store.flush()
    assertEquals(names(directory), Set("DDDDDDDDDD.xbr", "EEEEEEEEEE.xbr", "FFFFFFFFFF.xbr"))
    assertEquals(store.read("EEEEEEEEEE").map(Replay.read), Some(Right(replay(4))))
    assertEquals(store.read("AAAAAAAAAA"), None)
  }

  test("a name that is not the name of a replay reads nothing and writes nothing") {
    val directory = Files.createTempDirectory("xblast-replays")
    Files.writeString(directory.resolve("secret.xbr"), "secret")
    Files.writeString(directory.getParent.resolve("xblast-outside.xbr"), "outside")
    val store = new ReplayStore(directory)
    val wrong = Seq(
      "secret",
      "../xblast-outside",
      "..",
      "",
      "AAAAAAAAA",
      "AAAAAAAAAAA",
      "aaaaaaaaaa",
      "AAAA/AAAAA",
      "AAAAAAAAA1"
    )
    for id <- wrong do
      assertEquals(store.read(id), None, id)
      store.save(id, replay(1))
    store.flush()
    assertEquals(names(directory), Set("secret.xbr"))
    // a file that is too large for a replay is not read
    Files.write(directory.resolve("GGGGGGGGGG.xbr"), new Array[Byte](Replay.MaxBytes + 1))
    assertEquals(store.read("GGGGGGGGGG"), None)
  }
