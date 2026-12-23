package org.bruchez.olivier.xblast.fidelity

import java.io.{BufferedInputStream, ByteArrayOutputStream, FileInputStream}
import java.nio.{ByteBuffer, ByteOrder}
import java.nio.charset.StandardCharsets
import java.nio.file.Path
import java.util.zip.GZIPInputStream

/** The state at one point of a trace: its hash, and its values when the trace is a full one. */
final case class TraceState(hash: Long, count: Int, values: Option[Array[Int]])

/** One frame of a trace: the actions of the players, then the state after the frame. */
/** @param scene
  *   what the screen shows after the frame, if the job had `scene=1`
  */
final case class TraceFrame(
    gameTime: Int,
    actions: Array[Byte],
    state: TraceState,
    scene: Option[TraceState] = None
)

/** A game played by the oracle (see oracle/README.md for the format). */
final case class Trace(
    header: Map[String, String],
    configSchema: Vector[(String, Int)],
    schema: Vector[(String, Int)],
    config: TraceState,
    start: TraceState,
    frames: Vector[TraceFrame],
    lastTeam: Int,
    end: TraceState,
    stored: Option[(Int, TraceState)]
):
  /** The players get the lives that the level recommends, if it does. */
  def useRecLives: Boolean = header.get("reclives").contains("1")

  /** In a game of several levels: the place of this level, from 0. */
  def index: Int = header.get("index").map(_.toInt).getOrElse(0)

  /** In a game of several levels: the players who leave the game just before this level. */
  def dropped: Vector[Int] =
    header.getOrElse("dropped", "").split(',').toVector.filter(_.nonEmpty).map(_.toInt)

  def level: String = header("level")
  def seed: Int = java.lang.Long.parseLong(header("seed")).toInt
  def players: Int = header("players").toInt
  def lives: Int = header("lives").toInt

  /** For each player: 0 for no team, or the team from 1 to 3. */
  def teams: Vector[Int] =
    val text = header.getOrElse("teams", "")
    Vector.tabulate(players) { i =>
      if i < text.length && text.charAt(i) >= '1' && text.charAt(i) <= '3' then text.charAt(i) - '0'
      else 0
    }

object Trace:

  /** The name of the field at a position of the state. */
  def fieldAt(schema: Vector[(String, Int)], position: Int): String =
    schema.takeWhile(_._2 <= position).lastOption match
      case Some((name, offset)) => s"$name[${position - offset}]"
      case None                 => s"[$position]"

  def read(path: Path): Trace =
    val raw = new BufferedInputStream(new FileInputStream(path.toFile))
    val in = if path.toString.endsWith(".gz") then new GZIPInputStream(raw) else raw
    val bytes =
      try
        val out = new ByteArrayOutputStream
        in.transferTo(out)
        out.toByteArray
      finally in.close()
    val buf = ByteBuffer.wrap(bytes).order(ByteOrder.LITTLE_ENDIAN)
    val magic = new Array[Byte](8)
    buf.get(magic)
    require(new String(magic, StandardCharsets.US_ASCII) == "XBORACL1", s"$path: not a trace")
    val headerBytes = new Array[Byte](buf.getInt())
    buf.get(headerBytes)
    val header = new String(headerBytes, StandardCharsets.ISO_8859_1).linesIterator
      .filter(_.contains("="))
      .map { line =>
        val eq = line.indexOf('=')
        line.substring(0, eq) -> line.substring(eq + 1)
      }
      .toMap
    require(header.get("version").contains("2"), s"$path: version 2 of the trace format expected")
    val full = header.get("full").contains("1")

    def schemaOf(key: String): Vector[(String, Int)] =
      header.getOrElse(key, "").split(',').toVector.filter(_.contains("@")).map { item =>
        val at = item.lastIndexOf('@')
        item.substring(0, at) -> item.substring(at + 1).toInt
      }

    def state(withValues: Boolean): TraceState =
      val hash = buf.getLong()
      val count = buf.getInt()
      val values =
        if withValues then
          val array = new Array[Int](count)
          var i = 0
          while i < count do
            array(i) = buf.getInt()
            i += 1
          Some(array)
        else None
      TraceState(hash, count, values)

    var config: TraceState = null
    var start: TraceState = null
    var end: TraceState = null
    var lastTeam = 0
    var stored: Option[(Int, TraceState)] = None
    val frames = Vector.newBuilder[TraceFrame]
    var pending: Option[TraceFrame] = None
    def flush(): Unit =
      pending.foreach(frames += _)
      pending = None
    while buf.hasRemaining do
      val kind = buf.get().toChar
      val time = buf.getInt()
      kind match
        case 'C' => config = state(withValues = true)
        case 'S' => start = state(full)
        case 'F' =>
          val actions = new Array[Byte](buf.get() & 0xff)
          buf.get(actions)
          flush()
          pending = Some(TraceFrame(time, actions, state(full)))
        case 'D' =>
          pending = pending.map(_.copy(scene = Some(state(full))))
        case 'E' =>
          lastTeam = buf.getInt()
          end = state(full)
        case 'R' =>
          val team = buf.getInt()
          stored = Some((team, state(full)))
        case other => sys.error(s"$path: unknown record '$other'")
    flush()
    require(config != null && start != null && end != null, s"$path: incomplete trace")
    Trace(
      header,
      schemaOf("configschema"),
      schemaOf("schema"),
      config,
      start,
      frames.result(),
      lastTeam,
      end,
      stored
    )
