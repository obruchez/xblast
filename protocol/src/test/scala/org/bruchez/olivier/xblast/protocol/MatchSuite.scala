package org.bruchez.olivier.xblast.protocol

import scala.collection.mutable
import scala.util.Random

import org.bruchez.olivier.xblast.sim.{ReferenceData, ScoreBoard}

/** A match on the server and on its clients, without a network: the messages go from one to the
  * others by hand, on time or late.
  */
class MatchSuite extends munit.FunSuite:

  import ServerMessage.*

  private val names = ReferenceData.levels.keys.toVector.sorted
  private val files: Map[String, LevelFile] =
    ReferenceData.levels.map((name, text) => name -> new LevelFile(name, text))

  private def host(setup: MatchSetup, seed: Int): MatchHost =
    new MatchHost(setup, files.get, i => (names((i * 7 + seed) % names.length), seed + i), seed)

  private def setup(humans: Int, bots: Int, lives: Int = 1, wins: Int = 2): MatchSetup =
    val n = humans + bots
    MatchSetup(
      Vector.tabulate(n)(p => s"Player ${p + 1}"),
      Vector.fill(n)(0),
      Vector.tabulate(n)(_ >= humans),
      lives,
      wins
    )

  private def randomKey(random: Random): Int = random.nextInt(8) match
    case d if d < 5 => 1 + d
    case 7          => 0x10
    case _          => 0x08

  private def view(setup: MatchSetup, you: Int): MatchView =
    val v = new MatchView(files.get)
    v.receive(MatchStart(setup, you))
    v

  /** The players say that they are ready, and the first frame is played. */
  private def started(h: MatchHost): Vector[ServerMessage] =
    val first = h.start()
    for p <- 0 until h.setup.players do h.input(p, 0x08)
    assertEquals(h.tick(), Vector.empty)
    assertEquals(h.phase, MatchPhase.Playing)
    first

  test("three clients follow a whole match: on time, late, and one that comes in the middle") {
    val s = setup(humans = 2, bots = 2)
    val h = host(s, 3)
    val random = new Random(1)
    val direct = view(s, 0)
    val slow = view(s, 1)
    var late: Option[MatchView] = None
    // the slow client gets each message some frames after it was sent, in the same order
    val waiting = mutable.Queue.empty[(Int, ServerMessage)]
    var lastDelivery = 0
    var tick = 0
    var checks = 0
    def deliver(messages: Vector[ServerMessage]): Unit =
      for m <- messages do
        direct.receive(m)
        late.foreach(_.receive(m))
        lastDelivery = math.max(lastDelivery, tick + random.nextInt(8))
        waiting.enqueue(lastDelivery -> m)
        if m.isInstanceOf[Check] then checks += 1
    deliver(h.start())
    while h.phase != MatchPhase.Over && tick < 300000 do
      tick += 1
      if random.nextInt(3) == 0 then h.input(0, randomKey(random))
      if random.nextInt(4) == 0 then h.input(1, randomKey(random))
      deliver(h.tick())
      while waiting.headOption.exists(_._1 <= tick) do slow.receive(waiting.dequeue()._2)
      // somebody comes to watch: the history of the match, then the messages like the others
      if tick == 900 then
        val watcher = view(s, -1)
        h.history.foreach(watcher.receive)
        late = Some(watcher)
      // the client without delay is always exactly where the server is
      assertEquals(direct.problem, None)
      // (the level starts on the server one frame before its first frame goes out)
      if !(h.phase == MatchPhase.Playing && direct.phase == MatchPhase.Intro) then
        assertEquals(direct.phase, h.phase)
      if tick % 97 == 0 then
        assertEquals(direct.game.map(_.gameTime), h.game.map(_.gameTime))
        assertEquals(direct.game.map(_.state.hash), h.game.map(_.state.hash))
    assertEquals(h.phase, MatchPhase.Over)
    waiting.foreach((_, m) => slow.receive(m))
    // a match is several levels, and the clients checked their state many times
    assert(h.levelIndex >= 1, h.levelIndex)
    assert(checks > 50, checks)
    assert(late.nonEmpty)
    val end = h.game.get
    assert(end.maxNumWins == 2 || end.players.count(_.inActive == 0) <= 1)
    // somebody who was not there at all, and gets the history afterwards
    val after = view(s, -1)
    h.history.foreach(after.receive)
    for v <- Vector(direct, slow, late.get, after) do
      assertEquals(v.problem, None)
      assertEquals(v.phase, MatchPhase.Over)
      assertEquals(v.levelIndex, h.levelIndex)
      assertEquals(v.game.get.state.hash, end.state.hash)
      assertEquals(
        v.game.get.players.map(_.victories).toVector,
        end.players.map(_.victories).toVector
      )
    assertEquals(late.get.you, -1)
    assertEquals(slow.you, 1)
  }

  test("a late key counts for the next frame, and a silent player stands still") {
    val h = host(setup(humans = 2, bots = 0), 5)
    started(h)
    // two keys in the same frame: one frame each
    h.input(0, 5)
    h.input(0, 1)
    assertEquals(h.tick().head, Frames(1, Vector(5, 0)))
    h.input(1, 0x08)
    assertEquals(h.tick().head, Frames(2, Vector(1, 0x08)))
    assertEquals(h.tick().head, Frames(3, Vector(0, 0)))
    // too many keys at once: the oldest ones are lost
    for key <- 1 to 9 do h.input(1, key)
    val played = Vector.fill(7)(h.tick().head).collect { case Frames(_, actions) => actions(1) }
    assertEquals(played, Vector(4, 5, 6, 7, 8, 9, 0))
    // not a player, or the keys of somebody else's bot: nothing happens
    val bots = host(setup(humans = 1, bots = 1), 5)
    started(bots)
    bots.input(1, 5)
    bots.input(-1, 5)
    bots.input(2, 5)
    val Frames(_, actions) = bots.tick().head: @unchecked
    assertEquals(actions(0), 0)
  }

  test("the level starts when everybody is ready, or after 15 seconds") {
    val h = host(setup(humans = 2, bots = 1), 2)
    h.start()
    h.input(0, 0x08)
    // a direction does not mean "ready"
    h.input(1, 5)
    for _ <- 1 until MatchHost.IntroFrames do
      assertEquals(h.tick(), Vector.empty)
      assertEquals(h.phase, MatchPhase.Intro)
    assertEquals(h.tick(), Vector.empty)
    assertEquals(h.phase, MatchPhase.Playing)
    // a player without connection is not waited for
    val other = host(setup(humans = 2, bots = 1), 2)
    other.start()
    other.connect(1, false)
    other.input(0, 0x08)
    other.tick()
    assertEquals(other.phase, MatchPhase.Playing)
  }

  /** Plays until the level with this number is shown, or until the match is over. */
  private def playTo(h: MatchHost, index: Int, v: MatchView): Vector[ServerMessage] =
    val all = Vector.newBuilder[ServerMessage]
    var ticks = 0
    while h.levelIndex < index && h.phase != MatchPhase.Over && ticks < 100000 do
      ticks += 1
      for p <- 0 until h.setup.players do h.input(p, 0x08)
      val out = h.tick()
      out.foreach(v.receive)
      all ++= out
    all.result()

  test("a player without connection is out of the match from the next level on") {
    val s = setup(humans = 2, bots = 2, wins = 5)
    val h = host(s, 4)
    val v = view(s, 0)
    h.start().foreach(v.receive)
    h.connect(1, false)
    val messages = playTo(h, 1, v)
    val at = messages.indexOf(Dropped(1))
    assert(at >= 0)
    assert(messages(at - 1).isInstanceOf[LevelEnd])
    assert(messages(at + 1).isInstanceOf[LevelStart])
    assert(h.game.get.players(1).inActive != 0)
    // the player is not dropped twice, and the clients follow
    assert(!playTo(h, 2, v).contains(Dropped(1)))
    assertEquals(v.problem, None)
    assertEquals(v.game.get.players(1).inActive, 1)
    assertEquals(v.game.get.state.hash, h.game.get.state.hash)
    // the keys of a player who is out do nothing
    h.input(1, 5)
  }

  test("when one player is left, the match is over") {
    val s = setup(humans = 2, bots = 0, wins = 9)
    val h = host(s, 6)
    val v = view(s, 1)
    h.start().foreach(v.receive)
    h.connect(0, false)
    val messages = playTo(h, 1, v)
    assertEquals(messages.takeRight(2), Vector(Dropped(0), MatchEnd))
    assertEquals(h.phase, MatchPhase.Over)
    assertEquals(h.levelIndex, 0)
    assertEquals(v.phase, MatchPhase.Over)
    assertEquals(v.problem, None)
    assertEquals(h.tick(), Vector.empty)
    assertEquals(h.history.last, MatchEnd)
  }

  test("a client that cannot follow stops, and says why") {
    val s = setup(humans = 2, bots = 1)
    val h = host(s, 9)
    val first = started(h)
    h.input(0, 5)
    val live = first ++ Vector.fill(45)(h.tick()).flatten

    def stopped(change: Vector[ServerMessage] => Vector[ServerMessage]): String =
      val v = view(s, 0)
      change(live).foreach(v.receive)
      val problem = v.problem.getOrElse(fail("the client goes on"))
      // nothing more is played
      val time = v.game.map(_.gameTime)
      h.history.foreach(v.receive)
      assertEquals(v.game.map(_.gameTime), time)
      assertEquals(v.problem, Some(problem))
      problem

    // unchanged, the messages are fine
    val good = view(s, 0)
    live.foreach(good.receive)
    assertEquals(good.problem, None)
    assertEquals(good.game.get.state.hash, h.game.get.state.hash)

    // a key that the server did not play: the next check finds it
    val changed = stopped(_.map {
      case Frames(3, actions) => Frames(3, actions.updated(1, 4))
      case m                  => m
    })
    assertEquals(changed, "another state at the frame 20")
    assertEquals(stopped(_.filter(_ != live(5))), "frame 6 after frame 4")
    assertEquals(stopped(m => m.take(4) ++ m.slice(3, 4) ++ m.drop(4)), "frame 3 after frame 3")
    assertEquals(
      stopped(_.map {
        case Frames(7, actions) => Frames(7, actions.drop(1))
        case m                  => m
      }),
      "half a frame"
    )
    assertEquals(stopped(m => m.head +: m), "level 0 after level 0")
    assertEquals(
      stopped(m => m.take(9) :+ LevelStart(1, "aqua", 0L, 1)),
      "a level before the end of the last one"
    )
    assertEquals(stopped(m => LevelEnd(0) +: m), "the end of a level that is not over")
    assertEquals(stopped(m => m.take(9) :+ LevelEnd(0)), "the end of a level that is not over")
    assertEquals(
      stopped(m => m.take(9) :+ MatchEnd),
      "the end of the match in the middle of a level"
    )
    assertEquals(stopped(m => m.take(9) :+ Dropped(1)), "a player leaves in the middle of a level")
    assertEquals(
      stopped(m => m.take(9) :+ Check(99, 0L)),
      "a check for the frame 99 at another time"
    )
    assertEquals(stopped(m => m.take(9) :+ Refused("no")), "refused: no")
    assertEquals(stopped(_.tail), "frame 1 outside a level".replace("frame 1", "a frame"))
    assertEquals(stopped(m => MatchStart(s, 0) +: m), "a match in a match")

    // a level that the client does not have, or has with another text
    val LevelStart(_, level, hash, seed) = live.head: @unchecked
    val without = new MatchView(name => files.get(name).filter(_.name != level))
    (MatchStart(s, 0) +: live).foreach(without.receive)
    assertEquals(without.problem, Some(s"no level $level"))
    val other =
      new MatchView(name => Some(new LevelFile(name, ReferenceData.levels(name) + "\n; changed\n")))
    (MatchStart(s, 0) +: live).foreach(other.receive)
    assertEquals(other.problem, Some(s"another text for the level $level"))
    assertNotEquals(hash, 0L)
    assertEquals(seed, 9)

    // a level before the match
    val early = new MatchView(files.get)
    early.receive(live.head)
    assertEquals(early.problem, Some("a level before the match"))
  }

  test("what the screens show between the levels does not change the match") {
    val s = setup(humans = 2, bots = 2, wins = 3)
    val h = host(s, 11)
    val random = new Random(8)
    // one screen with the clock of the server, one whose clock is slow and that gets its
    // messages late, one that never animates anything, one that comes in the middle
    val onTime = new MatchScreen(files.get, 1)
    val slow = new MatchScreen(files.get, 2)
    val still = new MatchScreen(files.get, 3)
    var late: Option[MatchScreen] = None
    val screens = Vector(onTime, slow, still)
    val waiting = mutable.Queue.empty[(Int, ServerMessage)]
    val stages = mutable.LinkedHashSet.empty[MatchScreen.Stage]
    val events = mutable.ArrayBuffer.empty[ScreenEvent]
    var boards = 0
    var tick = 0
    def deliver(messages: Vector[ServerMessage]): Unit =
      for m <- messages do
        events ++= onTime.receive(m)
        still.receive(m)
        late.foreach(_.receive(m))
        waiting.enqueue((tick + 30, m))
    screens.foreach(_.receive(MatchStart(s, 0)))
    deliver(h.start())
    while h.phase != MatchPhase.Over && tick < 300000 do
      tick += 1
      for p <- 0 until 2 do if random.nextInt(3) == 0 then h.input(p, randomKey(random))
      deliver(h.tick())
      events ++= onTime.tick()
      late.foreach(_.tick())
      if tick % 3 != 0 then slow.tick()
      while waiting.headOption.exists(_._1 <= tick) do slow.receive(waiting.dequeue()._2)
      stages += onTime.stage
      if onTime.stage == MatchScreen.Stage.Scores then boards += 1
      if tick == 700 then
        val screen = new MatchScreen(files.get, 4)
        screen.receive(MatchStart(s, -1))
        h.history.foreach(screen.receive)
        late = Some(screen)
      for screen <- Vector(onTime, still) ++ late do assertEquals(screen.view.problem, None)
    waiting.foreach((_, m) => slow.receive(m))
    assert(h.levelIndex >= 2, h.levelIndex)
    for screen <- screens ++ late do
      assertEquals(screen.view.problem, None)
      assertEquals(screen.view.phase, MatchPhase.Over)
      // (the state itself differs at the very end: the screen of the winner takes the last
      // explosions away, the server does not; every level before was checked each second)
      assertEquals(screen.view.game.get.gameTime, h.game.get.gameTime)
      assertEquals(
        screen.view.game.get.players.map(p => (p.victories, p.lives)).toVector,
        h.game.get.players.map(p => (p.victories, p.lives)).toVector
      )
      assertEquals(screen.stage, MatchScreen.Stage.Winner)
      // the winner goes on being shown
      screen.tick()
    // the screen with the clock of the server saw everything, in this order
    import MatchScreen.Stage.*
    assertEquals(stages.toVector, Vector(Intro, Playing, Jump, Scores, Winner))
    // the score board was there for 6 seconds after each level, the last one too
    val levels = h.levelIndex + 1
    assertEquals(boards, levels * (MatchHost.ScoreFrames + 1))
    // the pictures of each level, of the score board after it, and of the winner at the end
    val pictures = events.collect { case ScreenEvent.Blocks(p) => p == ScoreBoard.Pictures }
    assertEquals(pictures.toVector, Vector.fill(levels)(Vector(false, true)).flatten :+ true)
    assert(events.count(_ == ScreenEvent.Sounds) > 100)
    // the winner of the match is on the display, with its name
    val texts = onTime.display.get.sprites.filter(_.mode != 0).map(_.text).filter(_.nonEmpty)
    val winner = h.game.get.players.maxBy(_.victories).index
    assertEquals(texts.toVector, Vector(s"Player ${winner + 1}"))
  }

  test("the answer to a ping is given once") {
    val v = view(setup(humans = 2, bots = 0), 0)
    assertEquals(v.pong(), None)
    v.receive(Pong(42))
    v.receive(Welcome(1, 1, 5L))
    assertEquals(v.pong(), Some(42))
    assertEquals(v.pong(), None)
    assertEquals(v.problem, None)
  }
