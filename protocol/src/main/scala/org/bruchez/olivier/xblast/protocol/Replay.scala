package org.bruchez.olivier.xblast.protocol

import java.io.ByteArrayOutputStream
import java.nio.charset.StandardCharsets.US_ASCII

import org.bruchez.olivier.xblast.sim.Rules

/** A match to play again: who played, then what the server sent, level by level (the history of
  * `MatchHost`). A few kilobytes per level.
  *
  * A replay only makes sense with the rules that it was played with, and with the same level files:
  * it names its version of the rules, and each level comes with the hash of its text.
  *
  * @param messages
  *   `LevelStart`, `Frames`, `Check`, `LevelEnd`, `Dropped` and `MatchEnd`, in the order of the
  *   match
  */
final case class Replay(rules: Int, setup: MatchSetup, messages: Vector[ServerMessage]):
  import ServerMessage.*

  /** The frames of the match that were played. */
  def frames: Int = messages.collect { case Frames(_, actions) =>
    actions.length / setup.players
  }.sum

  def levels: Int = messages.count(_.isInstanceOf[LevelStart])

  /** Plays the whole match at once, and says what is wrong with it, if anything: a level that is
    * missing, or a game that does not go the way the replay says.
    */
  def verify(levels: String => Option[LevelFile]): Option[String] =
    if rules != Rules.Version then Some(s"the replay is for the rules $rules")
    else
      val view = new MatchView(levels)
      view.receive(MatchStart(setup, -1))
      messages.foreach(view.receive)
      view.problem

object Replay:
  import ServerMessage.*

  /** the first bytes of a replay file */
  val Magic = "XBREPLAY1"

  /** the largest replay file, in bytes: more than a match of 2 hours */
  val MaxBytes: Int = 4 << 20

  /** The match of a host, as far as it went. */
  def of(host: MatchHost): Replay = Replay(Rules.Version, host.setup, host.history)

  private def i32(out: ByteArrayOutputStream, v: Int): Unit =
    out.write(v >>> 24)
    out.write(v >>> 16)
    out.write(v >>> 8)
    out.write(v)

  /** The file: the magic bytes, the version of the rules, then each message with its length before
    * it; the first message is the `MatchStart`.
    */
  def write(replay: Replay): Array[Byte] =
    val out = new ByteArrayOutputStream
    out.write(Magic.getBytes(US_ASCII))
    i32(out, replay.rules)
    for message <- MatchStart(replay.setup, -1) +: replay.messages do
      val bytes = Codec.encode(message)
      i32(out, bytes.length)
      out.write(bytes)
    out.toByteArray

  /** Reads a file that can come from anywhere: it is a replay, or the reason why it is not. */
  def read(bytes: Array[Byte]): Either[String, Replay] =
    val magic = Magic.getBytes(US_ASCII)
    if bytes.length > MaxBytes then Left("the file is too large")
    else if bytes.length < magic.length + 4 || !bytes.startsWith(magic) then Left("not a replay")
    else
      def int(at: Int): Int =
        ((bytes(at) & 0xff) << 24) | ((bytes(at + 1) & 0xff) << 16) |
          ((bytes(at + 2) & 0xff) << 8) | (bytes(at + 3) & 0xff)
      val rules = int(magic.length)
      var at = magic.length + 4
      val messages = Vector.newBuilder[ServerMessage]
      var problem: Option[String] = None
      while problem.isEmpty && at < bytes.length do
        if bytes.length - at < 4 then problem = Some("the file is cut")
        else
          val length = int(at)
          at += 4
          if length < 0 || length > bytes.length - at then problem = Some("the file is cut")
          else
            Codec.decodeServer(bytes.slice(at, at + length)) match
              case Left(why)      => problem = Some(why)
              case Right(message) => messages += message
            at += length
      problem match
        case Some(why) => Left(why)
        case None      =>
          messages.result() match
            case MatchStart(setup, -1) +: rest if rest.forall(inMatch) =>
              Right(Replay(rules, setup, rest))
            case _ => Left("not the messages of a match")

  private def inMatch(message: ServerMessage): Boolean = message match
    case _: LevelStart | _: Frames | _: Check | _: LevelEnd | _: Dropped | MatchEnd => true
    case _                                                                          => false

/** Gives the messages of a replay back at the pace of the match: one frame per call, with a pause
  * before each level (to read what the level is like) and after it (for the winners and the score
  * board).
  */
final class ReplayPlayer(replay: Replay):
  import ServerMessage.*

  private var rest: Vector[ServerMessage] = MatchStart(replay.setup, -1) +: replay.messages
  // the frames of the level that are not played yet, and the time of the first of them
  private var actions = Vector.empty[Int]
  private var time = 0
  private var pause = 0

  def finished: Boolean = rest.isEmpty && actions.isEmpty

  /** Before the first frame: gives at once everything that comes before a level of the match, to
    * start the replay there. Nothing if the match has no such level.
    *
    * @param level
    *   the index of the level in the match, from 0
    */
  def skipTo(level: Int): Vector[ServerMessage] =
    val at = rest.indexWhere {
      case LevelStart(index, _, _, _) => index == level
      case _                          => false
    }
    if at <= 0 || actions.nonEmpty || pause > 0 then Vector.empty
    else
      val before = rest.take(at)
      rest = rest.drop(at)
      before

  /** The messages of the next frame of time (50 milliseconds at the speed of the match). */
  def next(): Vector[ServerMessage] =
    if pause > 0 then
      pause -= 1
      Vector.empty
    else
      // what takes no time, up to the frames of a level; then one frame of them
      val before = if actions.isEmpty then quick() else Vector.empty
      if actions.isEmpty then before
      else
        val players = replay.setup.players
        val frame = Frames(time, actions.take(players))
        actions = actions.drop(players)
        time += 1
        // what follows the last frame of a level comes with it
        (before :+ frame) ++ (if actions.isEmpty then quick() else Vector.empty)

  /** The messages that take no time, up to the next one that does. */
  private def quick(): Vector[ServerMessage] =
    val out = Vector.newBuilder[ServerMessage]
    var go = true
    while go && rest.nonEmpty do
      val message = rest.head
      rest = rest.tail
      message match
        case Frames(first, all) =>
          if all.nonEmpty then
            actions = all
            time = first
            go = false
        case _: LevelStart =>
          out += message
          pause = ReplayPlayer.IntroFrames
          go = false
        case _: LevelEnd =>
          out += message
          pause = MatchHost.EndFrames + MatchHost.ScoreFrames
          go = false
        case _ => out += message
    out.result()

object ReplayPlayer:
  /** how long a level is shown before it is played again: 3 seconds */
  val IntroFrames = 60
