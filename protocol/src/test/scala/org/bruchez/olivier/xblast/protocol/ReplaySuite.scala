package org.bruchez.olivier.xblast.protocol

import scala.util.Random

import org.bruchez.olivier.xblast.sim.ReferenceData

class ReplaySuite extends munit.FunSuite:

  import ServerMessage.*
  import org.bruchez.olivier.xblast.sim.LevelEdit

  private val names = ReferenceData.levels.keys.toVector.sorted
  private val files: Map[String, LevelFile] =
    ReferenceData.levels.map((name, text) => name -> new LevelFile(name, text))

  /** A whole match: two players who press keys, two bots, one player who leaves. */
  private lazy val played: MatchHost =
    val setup = MatchSetup(
      Vector("Ann", "Bob", "Olli", "Norbert"),
      Vector.fill(4)(0),
      Vector(false, false, true, true),
      lives = 1,
      wins = 3
    )
    val host = new MatchHost(setup, files.get, i => (names((i * 5 + 2) % names.length), 40 + i), 9)
    val random = new Random(3)
    host.start()
    var ticks = 0
    while host.phase != MatchPhase.Over && ticks < 300000 do
      ticks += 1
      if ticks == 900 then host.connect(1, false)
      for p <- 0 until 2 do
        if random.nextInt(3) == 0 then
          host.input(p, if random.nextBoolean() then 0x08 else 1 + random.nextInt(5))
      host.tick()
    assertEquals(host.phase, MatchPhase.Over)
    host

  private lazy val replay = Replay.of(played)

  test("a replay is a small file, and comes back from its bytes") {
    val bytes = Replay.write(replay)
    assertEquals(Replay.read(bytes), Right(replay))
    assert(replay.levels >= 3, replay.levels)
    assert(replay.messages.contains(Dropped(1)))
    assertEquals(replay.messages.last, MatchEnd)
    // 4 bytes per frame, and little more
    assert(replay.frames > 500, replay.frames)
    assert(bytes.length < replay.frames * 4 + replay.levels * 120 + 200, bytes.length)
    assertEquals(new String(bytes.take(9), "US-ASCII"), "XBREPLAY1")
  }

  test("a replay plays the match again, to the same end") {
    assertEquals(replay.verify(files.get), None)
    val view = new MatchView(files.get)
    view.receive(MatchStart(replay.setup, -1))
    replay.messages.foreach(view.receive)
    assertEquals(view.phase, MatchPhase.Over)
    assertEquals(view.game.get.state.hash, played.game.get.state.hash)
    // the state at the end of each level is in the replay
    assertEquals(replay.messages.count(_.isInstanceOf[Check]), replay.levels)
  }

  test("a replay that was changed, or that is for other rules or other levels, is found out") {
    // one key of one frame
    val at = replay.messages.indexWhere(_.isInstanceOf[Frames])
    val Frames(first, actions) = replay.messages(at): @unchecked
    val key = actions.indexWhere(_ == 0x08)
    val changed =
      replay.copy(messages = replay.messages.updated(at, Frames(first, actions.updated(key, 0))))
    assert(
      changed.verify(files.get).exists(_.startsWith("another state")),
      changed.verify(files.get)
    )
    // a level without its last frames
    val shorter =
      replay.copy(messages = replay.messages.updated(at, Frames(first, actions.dropRight(40))))
    assert(shorter.verify(files.get).nonEmpty)
    assertEquals(replay.copy(rules = 2).verify(files.get), Some("the replay is for the rules 2"))
    val LevelStart(_, level, _, _) = replay.messages.head: @unchecked
    assertEquals(
      replay.verify(name => files.get(name).filter(_.name != level)),
      Some(s"no level $level")
    )
  }

  test("what is not a replay file is refused") {
    val bytes = Replay.write(replay)
    assertEquals(Replay.read(Array.empty), Left("not a replay"))
    assertEquals(Replay.read("XBREPLAY2".getBytes ++ bytes.drop(9)), Left("not a replay"))
    assertEquals(Replay.read(new Array[Byte](Replay.MaxBytes + 1)), Left("the file is too large"))
    assert(Replay.read(bytes.dropRight(1)).isLeft)
    assert(Replay.read(bytes :+ 0.toByte).isLeft)
    // a length that is larger than the file, or negative
    val long = bytes.clone()
    long(13) = 0x7f
    assertEquals(Replay.read(long), Left("the file is cut"))
    val negative = bytes.clone()
    negative(13) = 0xff.toByte
    assertEquals(Replay.read(negative), Left("the file is cut"))
    // messages that are not those of a match, or no match at all
    def file(messages: ServerMessage*): Array[Byte] =
      val body = messages.flatMap { m =>
        val b = Codec.encode(m)
        Seq(
          (b.length >>> 24).toByte,
          (b.length >>> 16).toByte,
          (b.length >>> 8).toByte,
          b.length.toByte
        ) ++ b
      }
      bytes.take(13) ++ body
    assertEquals(
      Replay.read(file(MatchStart(replay.setup, -1))).map(_.messages),
      Right(Vector.empty)
    )
    assertEquals(Replay.read(file()), Left("not the messages of a match"))
    assertEquals(
      Replay.read(file(MatchStart(replay.setup, 0))),
      Left("not the messages of a match")
    )
    assertEquals(Replay.read(file(MatchEnd)), Left("not the messages of a match"))
    assertEquals(
      Replay.read(file(MatchStart(replay.setup, -1), Refused("no"))),
      Left("not the messages of a match")
    )
    // random changes: never an exception; what is read can be played or says why not
    val random = new Random(5)
    for _ <- 0 until 300 do
      val broken = bytes.clone()
      for _ <- 0 until 1 + random.nextInt(3) do
        broken(random.nextInt(broken.length)) = random.nextInt(256).toByte
      Replay.read(broken).foreach(_.verify(files.get))
  }

  test("the player can start at any level of the match") {
    val last = replay.levels - 1
    val player = new ReplayPlayer(replay)
    val screen = new MatchScreen(files.get, 1)
    val before = player.skipTo(last)
    assertEquals(before.count(_.isInstanceOf[LevelStart]), last)
    before.foreach(screen.receive)
    assertEquals(screen.view.problem, None)
    assertEquals(screen.view.levelIndex, last - 1)
    // the scores are those of the levels that were skipped: all the wins but the last one
    val wins = screen.view.game.get.players.map(_.victories).sum
    assertEquals(wins, played.game.get.players.map(_.victories).sum - 1)
    var ticks = 0
    while !player.finished && ticks < 100000 do
      ticks += 1
      player.next().foreach(screen.receive)
      screen.tick()
    assertEquals(screen.view.problem, None)
    assertEquals(screen.view.phase, MatchPhase.Over)
    // (the screen of the winner changes the state: the time and the scores are compared)
    assertEquals(screen.view.game.get.gameTime, played.game.get.gameTime)
    assertEquals(
      screen.view.game.get.players.map(_.victories).toVector,
      played.game.get.players.map(_.victories).toVector
    )
    // a level that the match does not have, or the first one: nothing to skip
    assertEquals(new ReplayPlayer(replay).skipTo(replay.levels), Vector.empty)
    assertEquals(new ReplayPlayer(replay).skipTo(-1), Vector.empty)
    val first = new ReplayPlayer(replay)
    assertEquals(first.skipTo(0), Vector(MatchStart(replay.setup, -1)))
    // not in the middle of the replay
    val late = new ReplayPlayer(replay)
    for _ <- 0 until 100 do late.next()
    assertEquals(late.skipTo(last), Vector.empty)
  }

  test("the player gives the match back frame by frame, with its pauses") {
    val player = new ReplayPlayer(replay)
    val screen = new MatchScreen(files.get, 1)
    var ticks = 0
    var largest = 0
    val stages = scala.collection.mutable.LinkedHashSet.empty[MatchScreen.Stage]
    while !player.finished && ticks < 1000000 do
      ticks += 1
      val messages = player.next()
      largest = math.max(largest, messages.collect { case Frames(_, a) => a.length }.sum)
      messages.foreach(screen.receive)
      screen.tick()
      stages += screen.stage
      assertEquals(screen.view.problem, None)
    assert(player.finished)
    assertEquals(player.next(), Vector.empty)
    assertEquals(screen.view.phase, MatchPhase.Over)
    assertEquals(screen.view.game.get.gameTime, played.game.get.gameTime)
    // never more than one frame at a time
    assertEquals(largest, replay.setup.players)
    // the time of the match, with 3 seconds before each level and 9 seconds after it (and one
    // frame for the start of each level, and one for the end of the match)
    assertEquals(ticks, replay.frames + replay.levels * (ReplayPlayer.IntroFrames + 181) + 1)
    import MatchScreen.Stage.*
    assertEquals(stages.toVector, Vector(Intro, Playing, Jump, Scores, Winner))
  }

  test("a match on a level that the clients do not have: its text is in the replay") {
    val mine = LevelEdit.set(LevelEdit.Empty, "info", "name", "Mine")
    val own = new LevelFile(Protocol.OwnLevel, mine)
    val setup = MatchSetup(
      Vector("Ann", "Olli", "Norbert"),
      Vector.fill(3)(0),
      Vector(false, true, true),
      lives = 1,
      wins = 2
    )
    val host =
      new MatchHost(
        setup,
        name => Option.when(name == own.name)(own),
        i => (own.name, 7 + i),
        5,
        Vector(own)
      )
    val first = host.start()
    assertEquals(first.head, LevelText(Protocol.OwnLevel, mine))
    first(1) match
      case LevelStart(0, Protocol.OwnLevel, hash, 7) => assertEquals(hash, own.hash)
      case other                                     => fail(other.toString)
    val random = new Random(4)
    var ticks = 0
    while host.phase != MatchPhase.Over && ticks < 300000 do
      ticks += 1
      if random.nextInt(3) == 0 then
        host.input(0, if random.nextBoolean() then 0x08 else 1 + random.nextInt(5))
      host.tick()
    assertEquals(host.phase, MatchPhase.Over)
    // somebody who comes in the middle gets the text with the history
    assertEquals(host.history.head, LevelText(Protocol.OwnLevel, mine))
    val kept = Replay.read(Replay.write(Replay.of(host))).toOption.get
    assertEquals(kept.messages.head, LevelText(Protocol.OwnLevel, mine))
    assert(kept.levels >= 2)
    // the reader has none of the levels of the game: the replay is enough
    assertEquals(kept.verify(_ => None), None)
    // from a later level too
    val player = new ReplayPlayer(kept)
    val view = new MatchView(_ => None)
    player.skipTo(1).foreach(view.receive)
    while !player.finished do player.next().foreach(view.receive)
    assertEquals(view.problem, None)
    assertEquals(view.phase, MatchPhase.Over)
    assertEquals(view.game.get.level.name, "Mine")
    // a text that comes at the wrong time, or too many of them
    val late = new MatchView(_ => None)
    late.receive(LevelText(Protocol.OwnLevel, mine))
    assertEquals(late.problem, Some("the text of a level before the match"))
    val many = new MatchView(_ => None)
    many.receive(MatchStart(setup, 0))
    for i <- 0 to MatchView.MaxTexts do many.receive(LevelText(s"+$i", mine))
    assertEquals(many.problem, Some("too many texts of levels"))
    // another text than the one that the server plays
    val other = new MatchView(_ => None)
    other.receive(MatchStart(setup, 0))
    other.receive(LevelText(Protocol.OwnLevel, mine + "; changed\n"))
    other.receive(first(1))
    assertEquals(other.problem, Some("another text for the level +"))
  }
