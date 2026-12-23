package org.bruchez.olivier.xblast.protocol

import java.io.ByteArrayOutputStream
import java.nio.charset.StandardCharsets.UTF_8
import scala.util.control.NoStackTrace

/** The messages as bytes. One message per WebSocket frame: a tag, then the fields; numbers with the
  * high byte first.
  *
  * The bytes come from the network: the decoders accept exactly what the encoders write, and say
  * what is wrong with anything else. They never throw, and never make something large out of a
  * small message.
  */
object Codec:

  private final class Malformed(message: String) extends RuntimeException(message) with NoStackTrace

  private def bad(message: String): Nothing = throw new Malformed(message)

  private final class Writer:
    private val out = new ByteArrayOutputStream
    def u8(v: Int): Unit = out.write(v & 0xff)
    def i32(v: Int): Unit =
      u8(v >>> 24)
      u8(v >>> 16)
      u8(v >>> 8)
      u8(v)
    def i64(v: Long): Unit =
      i32((v >>> 32).toInt)
      i32(v.toInt)
    def string(s: String): Unit =
      val bytes = s.getBytes(UTF_8)
      require(bytes.length <= 255, "text too long for a message")
      u8(bytes.length)
      out.write(bytes, 0, bytes.length)
    def result: Array[Byte] = out.toByteArray

  private final class Reader(bytes: Array[Byte]):
    private var at = 0
    def left: Int = bytes.length - at
    def u8(): Int =
      if at >= bytes.length then bad("message too short")
      at += 1
      bytes(at - 1) & 0xff
    def i32(): Int = (u8() << 24) | (u8() << 16) | (u8() << 8) | u8()
    def i64(): Long = (i32().toLong << 32) | (i32().toLong & 0xffffffffL)
    def string(maxChars: Int): String =
      val length = u8()
      if length > left then bad("message too short")
      val s = new String(bytes, at, length, UTF_8)
      // bytes that are not a text are not replaced by something else: they are refused
      if !java.util.Arrays.equals(s.getBytes(UTF_8), bytes.slice(at, at + length)) then
        bad("not a text")
      at += length
      if s.length > maxChars then bad("text too long")
      s
    def end(): Unit = if left != 0 then bad("message too long")

  private def decode[A](bytes: Array[Byte], max: Int)(read: Reader => A): Either[String, A] =
    if bytes.length > max then Left("message too large")
    else
      try
        val reader = new Reader(bytes)
        val message = read(reader)
        reader.end()
        Right(message)
      catch case e: Malformed => Left(e.getMessage)

  // ---- client messages ----

  def encode(message: ClientMessage): Array[Byte] =
    val w = new Writer
    message match
      case ClientMessage.Hello(protocol, rules, name) =>
        w.u8(1)
        w.i32(protocol)
        w.i32(rules)
        w.string(name)
      case ClientMessage.Input(action) =>
        w.u8(2)
        w.u8(action)
      case ClientMessage.Ping(time) =>
        w.u8(3)
        w.i32(time)
    w.result

  def decodeClient(bytes: Array[Byte]): Either[String, ClientMessage] =
    decode(bytes, Protocol.MaxClientMessage) { r =>
      r.u8() match
        case 1 => ClientMessage.Hello(r.i32(), r.i32(), r.string(Protocol.MaxName))
        case 2 => ClientMessage.Input(r.u8())
        case 3 => ClientMessage.Ping(r.i32())
        case _ => bad("unknown message")
    }

  // ---- server messages ----

  private def writeSetup(w: Writer, s: MatchSetup): Unit =
    w.u8(s.players)
    for p <- 0 until s.players do
      w.string(s.names(p))
      w.u8(s.teams(p))
      w.u8(if s.bots(p) then 1 else 0)
    w.u8(s.lives)
    w.u8(s.wins)
    w.u8(if s.recLives then 1 else 0)

  private def flag(r: Reader): Boolean = r.u8() match
    case 0 => false
    case 1 => true
    case _ => bad("not a yes or a no")

  private def readSetup(r: Reader): MatchSetup =
    val players = r.u8()
    if players < 2 || players > Protocol.MaxPlayers then bad("wrong number of players")
    val all = Vector.fill(players)((r.string(Protocol.MaxName), r.u8(), flag(r)))
    val setup = MatchSetup(all.map(_._1), all.map(_._2), all.map(_._3), r.u8(), r.u8(), flag(r))
    if !setup.valid then bad("wrong match")
    setup

  def encode(message: ServerMessage): Array[Byte] =
    val w = new Writer
    message match
      case ServerMessage.Welcome(protocol, rules) =>
        w.u8(1)
        w.i32(protocol)
        w.i32(rules)
      case ServerMessage.Refused(reason) =>
        w.u8(2)
        w.string(reason)
      case ServerMessage.MatchStart(setup, you) =>
        w.u8(3)
        writeSetup(w, setup)
        w.u8(you)
      case ServerMessage.Dropped(player) =>
        w.u8(4)
        w.u8(player)
      case ServerMessage.LevelStart(index, level, levelHash, seed) =>
        w.u8(5)
        w.i32(index)
        w.string(level)
        w.i64(levelHash)
        w.i32(seed)
      case ServerMessage.Frames(first, actions) =>
        w.u8(6)
        w.i32(first)
        w.i32(actions.length)
        actions.foreach(w.u8)
      case ServerMessage.Check(time, hash) =>
        w.u8(7)
        w.i32(time)
        w.i64(hash)
      case ServerMessage.LevelEnd(lastTeam) =>
        w.u8(8)
        w.u8(lastTeam)
      case ServerMessage.MatchEnd =>
        w.u8(9)
      case ServerMessage.Pong(time) =>
        w.u8(10)
        w.i32(time)
    w.result

  def decodeServer(bytes: Array[Byte]): Either[String, ServerMessage] =
    decode(bytes, Protocol.MaxServerMessage) { r =>
      r.u8() match
        case 1 => ServerMessage.Welcome(r.i32(), r.i32())
        case 2 => ServerMessage.Refused(r.string(Protocol.MaxReason))
        case 3 =>
          val setup = readSetup(r)
          val you = r.u8()
          if you != 255 && you >= setup.players then bad("wrong player")
          ServerMessage.MatchStart(setup, if you == 255 then -1 else you)
        case 4 =>
          val player = r.u8()
          if player >= Protocol.MaxPlayers then bad("wrong player")
          ServerMessage.Dropped(player)
        case 5 =>
          val index = r.i32()
          if index < 0 then bad("wrong level number")
          ServerMessage.LevelStart(index, r.string(Protocol.MaxLevelName), r.i64(), r.i32())
        case 6 =>
          val first = r.i32()
          val count = r.i32()
          // the count must be the bytes that are really there: nothing is allocated before
          if first < 1 || count < 0 || count != r.left then bad("wrong frames")
          ServerMessage.Frames(first, Vector.fill(count)(r.u8()))
        case 7 =>
          val time = r.i32()
          if time < 0 then bad("wrong time")
          ServerMessage.Check(time, r.i64())
        case 8  => ServerMessage.LevelEnd(r.u8())
        case 9  => ServerMessage.MatchEnd
        case 10 => ServerMessage.Pong(r.i32())
        case _  => bad("unknown message")
    }
