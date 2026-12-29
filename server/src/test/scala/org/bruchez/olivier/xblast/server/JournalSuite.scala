package org.bruchez.olivier.xblast.server

import java.io.{ByteArrayOutputStream, PrintStream}
import java.nio.file.Files
import java.time.{Instant, LocalDate}

class JournalSuite extends munit.FunSuite:

  private def at(text: String): Instant = Instant.parse(text)

  private val entries = Vector(
    at("2026-12-29T08:00:00Z") -> Event.Started,
    at("2026-12-29T20:00:05Z") -> Event.Came("Ann", true),
    at("2026-12-29T20:00:30Z") -> Event.Came("Sleepy Koala", false),
    at("2026-12-29T20:01:00Z") -> Event.Entered("Ann", "QWERT"),
    at("2026-12-29T20:01:10Z") -> Event.Entered("Sleepy Koala", "QWERT"),
    at("2026-12-29T20:02:00Z") -> Event.MatchStarted("QWERT", Vector("Ann", "Sleepy Koala"), 2),
    at("2026-12-29T20:12:30Z") -> Event.MatchEnded("QWERT", 630, 4, "over"),
    at("2026-12-29T20:13:00Z") -> Event.Went("Sleepy Koala", 750),
    at("2026-12-30T00:10:05Z") -> Event.Went("Ann", 15000),
    at("2026-12-30T09:00:00Z") -> Event.Came("ann", true),
    at("2026-12-30T09:00:10Z") -> Event.Went("ann", 10)
  )

  private def run(args: String*): (Int, Vector[String]) =
    val bytes = new ByteArrayOutputStream
    val code = Journal.run(args, new PrintStream(bytes, true, "UTF-8"))
    (code, bytes.toString("UTF-8").linesIterator.toVector)

  test("an event is one line, and the line is the event again") {
    for (time, event) <- entries do
      val line = Journal.line(time, event)
      assert(!line.contains("\n"), line)
      assertEquals(Journal.parse(line), Some((time, event)), line)
    assertEquals(
      Journal.line(at("2026-12-29T20:02:00.789Z"), entries(5)._2),
      "2026-12-29T20:02:00Z\tmatch\tQWERT\t2\tAnn\tSleepy Koala"
    )
    // a line that is not of the journal is no event
    for line <- Vector("", "hello", "2026-12-29T20:02:00Z\tcame", "now\tcame\tAnn\tguest") do
      assertEquals(Journal.parse(line), None, line)
  }

  test("the journal is a file that stays, and a full file becomes the old one") {
    val file = Files.createTempDirectory("xblast-journal").resolve("sub").resolve("journal.tsv")
    var time = at("2026-12-29T20:00:00Z")
    def journal(max: Long) = new Journal(file, () => time, max)
    val first = journal(Journal.MaxBytes)
    first.write(Event.Started)
    first.write(Event.Came("Ann", false))
    first.flush()
    // the server starts again: the lines of before are there
    val second = journal(Journal.MaxBytes)
    time = time.plusSeconds(60)
    second.write(Event.Started)
    second.flush()
    assertEquals(
      Journal.read(file).map(_._2),
      Vector(Event.Started, Event.Came("Ann", false), Event.Started)
    )
    // a file that is full: its lines are in the old file, and both are read in their order
    val small = journal(Files.size(file) + 10)
    small.write(Event.Went("Ann", 61))
    small.flush()
    assert(Files.isRegularFile(Journal.old(file)))
    assertEquals(Files.readAllLines(file).size, 1)
    assertEquals(Journal.read(file).map(_._2).last, Event.Went("Ann", 61))
    assertEquals(Journal.read(file).length, 4)
    // and the old file of before goes away
    val tiny = journal(1)
    tiny.write(Event.Went("Bob", 7))
    tiny.write(Event.Went("Carl", 8))
    tiny.flush()
    assertEquals(Journal.read(file).map(_._2), Vector(Event.Went("Bob", 7), Event.Went("Carl", 8)))
  }

  test("the days, the names and the story of a day") {
    assertEquals(Journal.span(15000), "4:10:00")
    val days = Journal.days(entries)
    assertEquals(days.length, 3)
    assertEquals(
      days(1).split(" +").toVector,
      Vector("2026-12-29", "2", "2", "0:12:30", "1", "0:10:30")
    )
    assertEquals(
      days(2).split(" +").toVector,
      Vector("2026-12-30", "1", "1", "4:10:10", "0", "0:00:00")
    )
    // a name is the same with other capitals; the last one seen comes first
    val names = Journal.names(entries)
    assertEquals(names.length, 2)
    assert(names(0).startsWith("ann "), names(0))
    assert(names(0).contains("2 visits") && names(0).contains("4:10:10"), names(0))
    assert(names(0).contains("1 matches") && names(0).endsWith("2026-12-30  (account)"), names(0))
    assert(
      names(1).startsWith("Sleepy Koala") && names(1).endsWith("last seen 2026-12-29"),
      names(1)
    )
    val story = Journal.story(entries, LocalDate.parse("2026-12-29"))
    assertEquals(story.length, 8)
    assertEquals(story(0), "08:00  the server started")
    assertEquals(story(5), "20:02  a match starts in the room QWERT: Ann, Sleepy Koala, and 2 bots")
    assertEquals(
      story(6),
      "20:12:30  the match of the room QWERT ends (over) after 0:10:30, in its level 4"
    )
  }

  test("the commands of the journal") {
    val file = Files.createTempDirectory("xblast-journal").resolve("journal.tsv")
    assertEquals(run(file.toString), (1, Vector(s"there is no journal file $file")))
    val lines = entries.map((time, event) => Journal.line(time, event))
    Files.write(
      file,
      (lines :+ "a line of something else").mkString("", "\n", "\n").getBytes("UTF-8")
    )
    val (code, days) = run(file.toString)
    assertEquals(code, 0)
    assertEquals(days.length, 4)
    assert(days(1).startsWith("2026-12-29"), days(1))
    val (_, names) = run(file.toString, "names")
    assertEquals(names.last, "2 names")
    val (_, story) = run(file.toString, "day", "2026-12-30")
    assertEquals(story.last, "3 events on 2026-12-30 (UTC)")
    assertEquals(run(file.toString, "day", "yesterday"), (2, Vector(Journal.Usage)))
    assertEquals(run(file.toString, "what"), (2, Vector(Journal.Usage)))
    assertEquals(run(), (2, Vector(Journal.Usage)))
  }
