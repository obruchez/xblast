package org.bruchez.olivier.xblast.server

import java.util.concurrent.{ConcurrentHashMap, ExecutorService, Executors, TimeUnit}
import java.util.concurrent.atomic.AtomicInteger

import org.slf4j.LoggerFactory

import org.bruchez.olivier.xblast.protocol.{PlayedGame, RankChange, Standing}

/** The accounts, as the hub uses them. The work is slow (the disk, the hash of a password), so it
  * is done somewhere else: each answer comes later, in the thread of the hub.
  */
trait Accounts:

  /** True if an account has this name: a guest cannot take it. Answers at once. */
  def registered(name: String): Boolean

  /** The account of this name and password, or why not.
    *
    * @param create
    *   the account does not exist yet: it is made
    */
  def login(name: String, password: String, create: Boolean)(
      answer: Either[String, Account] => Unit
  ): Unit

  /** Another password for an account: see `AccountStore.changePassword`. */
  def changePassword(name: String, old: String, fresh: String)(answer: Option[String] => Unit): Unit

  /** A match ended: see `AccountStore.record`. */
  def record(players: Vector[(Long, Int)], replay: Option[String], levels: Int)(
      answer: Vector[RankChange] => Unit
  ): Unit

  /** The ranking list. */
  def standings(limit: Int)(answer: Vector[Standing] => Unit): Unit

  /** The last games of a player, the latest first. */
  def games(name: String, limit: Int)(answer: Vector[PlayedGame] => Unit): Unit

/** The accounts of a store, with a thread of their own.
  *
  * @param inHub
  *   runs something in the thread of the hub
  */
final class AccountService(store: AccountStore, inHub: Runnable => Unit)
    extends Accounts
    with AutoCloseable:
  import AccountService.*

  private val log = LoggerFactory.getLogger(classOf[AccountService])

  private val worker: ExecutorService = Executors.newSingleThreadExecutor { task =>
    val thread = new Thread(task, "accounts")
    thread.setDaemon(true)
    thread
  }

  // the keys of the names that have an account
  private val names = ConcurrentHashMap.newKeySet[String]()
  store.names.foreach(names.add)

  // the logins and the questions that wait for the worker: each one is some work, so there is
  // a limit
  private val waiting = new AtomicInteger

  // the ranking list, until something changes it
  @volatile private var list: Option[Vector[Standing]] = None

  private def later[T](failed: T)(work: => T)(answer: T => Unit): Unit =
    worker.execute { () =>
      val result =
        try work
        catch
          case e: Exception =>
            log.error("the accounts failed", e)
            failed
      inHub(() => answer(result))
    }

  def registered(name: String): Boolean = names.contains(AccountStore.key(name))

  def login(name: String, password: String, create: Boolean)(
      answer: Either[String, Account] => Unit
  ): Unit =
    if waiting.incrementAndGet() > MaxWaiting then
      waiting.decrementAndGet()
      answer(Left(Busy))
    else
      later[Either[String, Account]](Left(Busy)) {
        try
          val result =
            if create then store.register(name, password) else store.login(name, password)
          if create && result.isRight then
            names.add(AccountStore.key(name))
            list = None
          result
        finally waiting.decrementAndGet()
      }(answer)

  def changePassword(name: String, old: String, fresh: String)(
      answer: Option[String] => Unit
  ): Unit =
    // two hashes: this waits in the same line as the logins
    if waiting.incrementAndGet() > MaxWaiting then
      waiting.decrementAndGet()
      answer(Some(Busy))
    else
      later[Option[String]](Some(Busy)) {
        try store.changePassword(name, old, fresh)
        finally waiting.decrementAndGet()
      }(answer)

  def record(players: Vector[(Long, Int)], replay: Option[String], levels: Int)(
      answer: Vector[RankChange] => Unit
  ): Unit =
    later(Vector.empty[RankChange]) {
      val changes = store.record(players, replay, levels)
      if changes.nonEmpty then list = None
      changes
    }(answer)

  def standings(limit: Int)(answer: Vector[Standing] => Unit): Unit =
    list match
      case Some(known) => answer(known.take(limit))
      case None        =>
        later(Vector.empty[Standing]) {
          val all = store.standings(MaxList)
          list = Some(all)
          all
        }(all => answer(all.take(limit)))

  def games(name: String, limit: Int)(answer: Vector[PlayedGame] => Unit): Unit =
    if waiting.incrementAndGet() > MaxWaiting then
      waiting.decrementAndGet()
      answer(Vector.empty)
    else
      later(Vector.empty[PlayedGame]) {
        try store.games(name, limit)
        finally waiting.decrementAndGet()
      }(answer)

  /** Waits for the work that was asked for, then closes the store. */
  override def close(): Unit =
    worker.shutdown()
    worker.awaitTermination(30, TimeUnit.SECONDS)
    store.close()

object AccountService:

  /** the logins and the questions that can wait at the same time */
  val MaxWaiting = 20

  /** the lines of the ranking list that are kept ready */
  val MaxList = 200

  val Busy = "the server is busy: try again in a moment"
