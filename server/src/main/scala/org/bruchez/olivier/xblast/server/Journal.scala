package org.bruchez.olivier.xblast.server

import java.io.PrintStream
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path, Paths, StandardCopyOption, StandardOpenOption}
import java.time.{Instant, LocalDate, ZoneOffset}
import java.time.temporal.ChronoUnit
import java.util.concurrent.{ExecutorService, Executors, TimeUnit}
import scala.jdk.CollectionConverters.*
import scala.util.Try

import org.slf4j.LoggerFactory

/** The journal of the server: who came, for how long, and what matches were played. One line of
  * text per event, with the time, in a file that stays when the server is installed again.
  *
  * The journal has names and codes of rooms, and no address. It does not grow without end: a file
  * that is full becomes the old file (`FILE.1`), and the old file of before goes away.
  *
  * The lines are written in a thread of the journal: the hub does not wait for the disk.
  *
  * From the command line, for the administrator of a server:
  *
  * {{{
  * sbt "server/runMain org.bruchez.olivier.xblast.server.Journal FILE"
  * }}}
  *
  *   - without a command: one line per day, with the visits, the time and the matches
  *   - `names`: one line per name
  *   - `day YYYY-MM-DD`: everything that happened on one day
  *
  * The file is the one of `XBLAST_JOURNAL`. All the times are UTC.
  */
final class Journal(
    file: Path,
    now: () => Instant = () => Instant.now(),
    maxBytes: Long = Journal.MaxBytes
):
  private val log = LoggerFactory.getLogger(classOf[Journal])

  Option(file.toAbsolutePath.getParent).foreach(Files.createDirectories(_))

  private val writer: ExecutorService = Executors.newSingleThreadExecutor { task =>
    val thread = new Thread(task, "journal")
    thread.setDaemon(true)
    thread
  }

  /** Writes the event with the time of now, a little later. */
  def write(event: Event): Unit =
    val bytes = (Journal.line(now(), event) + "\n").getBytes(UTF_8)
    writer.execute { () =>
      try
        if Files.isRegularFile(file) && Files.size(file) + bytes.length > maxBytes then
          Files.move(file, Journal.old(file), StandardCopyOption.REPLACE_EXISTING)
        Files.write(file, bytes, StandardOpenOption.CREATE, StandardOpenOption.APPEND)
      catch case e: Exception => log.error("the journal could not be written", e)
    }

  /** Waits until everything that was given to `write` is on the disk. */
  def flush(): Unit =
    writer.submit((() => ()): Runnable).get(30, TimeUnit.SECONDS)

object Journal:
  /** the size of the file at which it becomes the old file */
  val MaxBytes: Long = 20L * 1024 * 1024

  val Usage = "Journal FILE [names | day YYYY-MM-DD]"

  /** The file that a full journal becomes. */
  def old(file: Path): Path = file.resolveSibling(file.getFileName.toString + ".1")

  // a field is one piece of a line
  private def clean(field: String): String = field.filter(c => c >= ' ' && c != 0x7f)

  /** One event as a line of the file: the time, the kind and what it is about, with tabs. */
  def line(time: Instant, event: Event): String =
    val fields = event match
      case Event.Started             => Vector("started")
      case Event.Came(name, account) => Vector("came", name, if account then "account" else "guest")
      case Event.Went(name, seconds) => Vector("went", name, seconds.toString)
      case Event.Entered(name, room) => Vector("entered", name, room)
      case Event.MatchStarted(room, players, bots) =>
        Vector("match", room, bots.toString) ++ players
      case Event.MatchEnded(room, seconds, levels, how) =>
        Vector("end", room, seconds.toString, levels.toString, how)
    (time.truncatedTo(ChronoUnit.SECONDS).toString +: fields.map(clean)).mkString("\t")

  /** The event of a line, if the line is one of the journal. */
  def parse(line: String): Option[(Instant, Event)] =
    line.split('\t').toVector match
      case time +: kind +: rest =>
        val event = (kind, rest) match
          case ("started", Vector())              => Some(Event.Started)
          case ("came", Vector(name, how))        => Some(Event.Came(name, how == "account"))
          case ("went", Vector(name, seconds))    => seconds.toIntOption.map(Event.Went(name, _))
          case ("entered", Vector(name, room))    => Some(Event.Entered(name, room))
          case ("match", room +: bots +: players) =>
            bots.toIntOption.map(Event.MatchStarted(room, players, _))
          case ("end", Vector(room, seconds, levels, how)) =>
            for
              s <- seconds.toIntOption
              l <- levels.toIntOption
            yield Event.MatchEnded(room, s, l, how)
          case _ => None
        for
          at <- Try(Instant.parse(time)).toOption
          e <- event
        yield (at, e)
      case _ => None

  /** Everything that the journal has: the old file, then the file. */
  def read(file: Path): Vector[(Instant, Event)] =
    Vector(old(file), file)
      .filter(Files.isRegularFile(_))
      .flatMap(Files.readAllLines(_, UTF_8).asScala)
      .flatMap(parse)

  private def day(time: Instant): LocalDate = time.atOffset(ZoneOffset.UTC).toLocalDate

  private def clock(time: Instant): String =
    time.atOffset(ZoneOffset.UTC).toLocalTime.truncatedTo(ChronoUnit.SECONDS).toString

  /** Seconds as hours, minutes and seconds. */
  def span(seconds: Long): String =
    f"${seconds / 3600}%d:${seconds / 60 % 60}%02d:${seconds % 60}%02d"

  /** One line per day: the visits, how many names they had, the time that the visits that ended on
    * this day took, the matches that started, and the time of the matches that ended.
    */
  def days(entries: Vector[(Instant, Event)]): Vector[String] =
    val head =
      f"${"day"}%-10s  ${"visits"}%6s  ${"names"}%5s  ${"connected"}%9s  ${"matches"}%7s  ${"played"}%8s"
    val rows = entries.groupBy((time, _) => day(time)).toVector.sortBy(_._1.toEpochDay).map {
      (date, events) =>
        val all = events.map(_._2)
        val names = all.collect { case Event.Came(name, _) => name.toLowerCase }
        val connected = all.collect { case Event.Went(_, seconds) => seconds.toLong }.sum
        val matches = all.count(_.isInstanceOf[Event.MatchStarted])
        val played = all.collect { case Event.MatchEnded(_, seconds, _, _) => seconds.toLong }.sum
        f"$date%-10s  ${names.length}%6d  ${names.distinct.length}%5d  ${span(connected)}%9s  " +
          f"$matches%7d  ${span(played)}%8s"
    }
    head +: rows

  /** One line per name, the last one seen first: the visits, their time, the matches as a player.
    */
  def names(entries: Vector[(Instant, Event)]): Vector[String] =
    val seen = entries.flatMap { (time, event) =>
      event match
        case Event.Came(name, _)               => Vector((name, time, event))
        case Event.Went(name, _)               => Vector((name, time, event))
        case Event.Entered(name, _)            => Vector((name, time, event))
        case Event.MatchStarted(_, players, _) => players.map((_, time, event))
        case _                                 => Vector.empty
    }
    seen.groupBy(_._1.toLowerCase).values.toVector.sortBy(-_.map(_._2.getEpochSecond).max).map {
      group =>
        val events = group.map(_._3)
        val visits = events.count(_.isInstanceOf[Event.Came])
        val connected = events.collect { case Event.Went(_, seconds) => seconds.toLong }.sum
        val matches = events.count(_.isInstanceOf[Event.MatchStarted])
        val account = events.exists { case Event.Came(_, true) => true; case _ => false }
        val last = day(group.map(_._2).maxBy(_.getEpochSecond))
        f"${group.last._1}%-20s  $visits%4d visits  ${span(connected)}%9s  $matches%4d matches  " +
          s"last seen $last${if account then "  (account)" else ""}"
    }

  /** Everything that happened on one day, in words. */
  def story(entries: Vector[(Instant, Event)], date: LocalDate): Vector[String] =
    entries.filter((time, _) => day(time) == date).map { (time, event) =>
      val what = event match
        case Event.Started             => "the server started"
        case Event.Came(name, account) => s"$name came (${if account then "account" else "guest"})"
        case Event.Went(name, seconds) => s"$name went, after ${span(seconds)}"
        case Event.Entered(name, room) => s"$name is in the room $room"
        case Event.MatchStarted(room, players, bots) =>
          s"a match starts in the room $room: ${players.mkString(", ")}, and $bots bots"
        case Event.MatchEnded(room, seconds, levels, how) =>
          s"the match of the room $room ends ($how) after ${span(seconds)}, in its level $levels"
      s"${clock(time)}  $what"
    }

  /** Runs one command.
    *
    * @return
    *   the exit code: 0 if the command did what it says
    */
  def run(args: Seq[String], out: PrintStream): Int =
    args match
      case Seq(file, rest*) if !Files.isRegularFile(Paths.get(file)) && rest.length <= 2 =>
        out.println(s"there is no journal file $file")
        1
      case Seq(file) =>
        days(read(Paths.get(file))).foreach(out.println)
        out.println("the times are UTC; a visit that goes on is not in the time yet")
        0
      case Seq(file, "names") =>
        val lines = names(read(Paths.get(file)))
        lines.foreach(out.println)
        out.println(s"${lines.length} names")
        0
      case Seq(file, "day", text) =>
        Try(LocalDate.parse(text)).toOption match
          case None =>
            out.println(Usage)
            2
          case Some(date) =>
            val lines = story(read(Paths.get(file)), date)
            lines.foreach(out.println)
            out.println(s"${lines.length} events on $date (UTC)")
            0
      case _ =>
        out.println(Usage)
        2

  def main(args: Array[String]): Unit = sys.exit(run(args.toSeq, System.out))
