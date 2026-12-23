package org.bruchez.olivier.xblast.server

import java.nio.file.{Files, Path, StandardCopyOption}
import java.util.concurrent.{ExecutorService, Executors, TimeUnit}
import scala.jdk.CollectionConverters.*

import org.slf4j.LoggerFactory

import org.bruchez.olivier.xblast.protocol.{Protocol, Replay}

/** The replays that the server keeps: one file per match, the oldest ones go away.
  *
  * The files are written in a thread of the store: the hub does not wait for the disk.
  *
  * @param max
  *   how many replays are kept
  */
final class ReplayStore(directory: Path, max: Int = ReplayStore.MaxReplays):
  import ReplayStore.*

  private val log = LoggerFactory.getLogger(classOf[ReplayStore])

  Files.createDirectories(directory)

  private val writer: ExecutorService = Executors.newSingleThreadExecutor { task =>
    val thread = new Thread(task, "replays")
    thread.setDaemon(true)
    thread
  }

  // the name is checked before it is part of a path: nothing outside the directory
  private def file(id: String): Option[Path] =
    Option.when(Protocol.validReplayId(id))(directory.resolve(id + Extension))

  /** Keeps the replay under this name, a little later. */
  def save(id: String, replay: Replay): Unit =
    for target <- file(id) do
      val bytes = Replay.write(replay)
      writer.execute { () =>
        try
          // the file is there whole, or not at all
          val part = directory.resolve(id + ".part")
          Files.write(part, bytes)
          Files.move(part, target, StandardCopyOption.ATOMIC_MOVE)
          prune()
        catch case e: Exception => log.error("a replay could not be written", e)
      }

  private def prune(): Unit =
    val stream = Files.newDirectoryStream(directory, "*" + Extension)
    val files =
      try stream.asScala.toVector
      finally stream.close()
    files
      .sortBy(Files.getLastModifiedTime(_).toMillis)
      .dropRight(max)
      .foreach(Files.deleteIfExists)

  /** The bytes of the replay with this name, if the store has it. */
  def read(id: String): Option[Array[Byte]] =
    file(id)
      .filter(Files.isRegularFile(_))
      .filter(Files.size(_) <= Replay.MaxBytes)
      .map(Files.readAllBytes)

  /** Waits until everything that was given to `save` is on the disk. */
  def flush(): Unit =
    writer.submit((() => ()): Runnable).get(30, TimeUnit.SECONDS)

object ReplayStore:
  val MaxReplays = 500
  val Extension = ".xbr"
