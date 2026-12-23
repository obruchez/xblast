package org.bruchez.olivier.xblast.server

import java.security.SecureRandom
import java.sql.{Connection, DriverManager, PreparedStatement, ResultSet}
import java.util.Locale
import scala.collection.mutable

import org.bruchez.olivier.xblast.protocol.Protocol
import org.bruchez.olivier.xblast.sim.GameSetup

/** An account: a name, and what its ranking is made of. */
final case class Account(id: Long, name: String, record: Atp.Record)

/** One line of the ranking list.
  *
  * @param points
  *   the ranking, in points
  */
final case class Standing(name: String, points: Int, games: Int):
  def official: Boolean = games >= Atp.OfficialGames

/** The ranking of a player before and after a game, in points. */
final case class RankChange(name: String, before: Int, after: Int)

/** A game in the history of a player.
  *
  * @param ended
  *   seconds since 1970
  * @param replay
  *   the name of the replay of the game, if the server kept one
  * @param score
  *   the points that the player got from the game
  * @param after
  *   the ranking after the game, in points
  */
final case class PlayedGame(ended: Long, replay: Option[String], wins: Int, score: Int, after: Int)

/** The accounts, in a database file: the names, the hashes of the passwords, the rankings and the
  * games that counted. No email address, nothing else about a person.
  *
  * One thread at a time: the store does slow things (the disk, the hash of a password), so it is
  * not for the thread of the game.
  *
  * @param file
  *   the database file, or ":memory:"
  * @param now
  *   seconds since 1970
  * @param cost
  *   the work for the hash of a new password
  */
final class AccountStore(
    file: String,
    now: () => Long,
    random: SecureRandom = new SecureRandom,
    cost: Passwords.Cost = Passwords.Default
) extends AutoCloseable:
  import AccountStore.*

  private val connection: Connection = DriverManager.getConnection("jdbc:sqlite:" + file)

  // every value goes into a statement as a parameter, never as a piece of its text
  private def prepare(sql: String, values: Seq[Any]): PreparedStatement =
    val statement = connection.prepareStatement(sql)
    for (value, i) <- values.zipWithIndex do
      value match
        case v: Long   => statement.setLong(i + 1, v)
        case v: Int    => statement.setInt(i + 1, v)
        case v: String => statement.setString(i + 1, v)
        case null      => statement.setNull(i + 1, java.sql.Types.VARCHAR)
        case other     => throw new IllegalArgumentException(other.toString)
    statement

  private def update(sql: String, values: Any*): Int =
    val statement = prepare(sql, values)
    try statement.executeUpdate()
    finally statement.close()

  private def query[T](sql: String, values: Any*)(row: ResultSet => T): Vector[T] =
    val statement = prepare(sql, values)
    try
      val rows = statement.executeQuery()
      val out = Vector.newBuilder[T]
      while rows.next() do out += row(rows)
      out.result()
    finally statement.close()

  /** All or nothing. */
  private def transaction[T](body: => T): T =
    connection.setAutoCommit(false)
    try
      val result = body
      connection.commit()
      result
    catch
      case e: Throwable =>
        connection.rollback()
        throw e
    finally connection.setAutoCommit(true)

  locally {
    update("PRAGMA foreign_keys = ON")
    val version = query("PRAGMA user_version")(_.getInt(1)).head
    if version == 0 then
      transaction {
        // the secrets are not in the table of the accounts: other kinds can come later
        update(
          "CREATE TABLE account (id INTEGER PRIMARY KEY, name TEXT NOT NULL, " +
            "name_key TEXT NOT NULL UNIQUE, created INTEGER NOT NULL, scores TEXT NOT NULL, " +
            "games INTEGER NOT NULL)"
        )
        update(
          "CREATE TABLE credential (" +
            "account INTEGER NOT NULL REFERENCES account(id) ON DELETE CASCADE, " +
            "kind TEXT NOT NULL, secret TEXT NOT NULL, created INTEGER NOT NULL, " +
            "PRIMARY KEY (account, kind))"
        )
        update(
          "CREATE TABLE game (id INTEGER PRIMARY KEY, ended INTEGER NOT NULL, replay TEXT, " +
            "levels INTEGER NOT NULL)"
        )
        update(
          "CREATE TABLE game_player (" +
            "game INTEGER NOT NULL REFERENCES game(id) ON DELETE CASCADE, " +
            "account INTEGER NOT NULL REFERENCES account(id) ON DELETE CASCADE, " +
            "wins INTEGER NOT NULL, stake INTEGER NOT NULL, score INTEGER NOT NULL, " +
            "ranking INTEGER NOT NULL, PRIMARY KEY (game, account))"
        )
        update("PRAGMA user_version = " + SchemaVersion)
      }
    else require(version == SchemaVersion, s"the database has the version $version")
  }

  // the wrong passwords of the accounts, for a while: the count, and when the first one was
  private val failures = mutable.Map.empty[String, (Int, Long)]

  private def account(rows: ResultSet): Account =
    val scores = rows.getString("scores").split(',').toVector.map(_.toInt)
    Account(rows.getLong("id"), rows.getString("name"), Atp.Record(scores, rows.getInt("games")))

  private def find(name: String): Option[Account] =
    query("SELECT * FROM account WHERE name_key = ?", key(name))(account).headOption

  private def byId(id: Long): Option[Account] =
    query("SELECT * FROM account WHERE id = ?", id)(account).headOption

  private def setSecret(id: Long, password: String): Unit =
    val secret = Passwords.hash(password, random, cost)
    update("DELETE FROM credential WHERE account = ? AND kind = 'password'", id)
    update(
      "INSERT INTO credential (account, kind, secret, created) VALUES (?, 'password', ?, ?)",
      id,
      secret,
      now()
    )

  /** The names that are taken, the way `key` writes them. */
  def names: Set[String] = query("SELECT name_key FROM account")(_.getString(1)).toSet

  def count: Int = query("SELECT COUNT(*) FROM account")(_.getInt(1)).head

  /** A new account, or why not. */
  def register(name: String, password: String): Either[String, Account] =
    val problem =
      if !Protocol.validName(name) then Some("this name cannot be used")
      else if Reserved(key(name)) then Some("this name is the name of a bot")
      else
        Passwords
          .problem(password)
          .orElse(Option.when(find(name).nonEmpty)("this name is taken"))
          .orElse(Option.when(count >= MaxAccounts)("the server has no room for a new account"))
    problem.toLeft {
      transaction {
        update(
          "INSERT INTO account (name, name_key, created, scores, games) VALUES (?, ?, ?, ?, 0)",
          name,
          key(name),
          now(),
          Atp.New.scores.mkString(",")
        )
        val created = find(name).get
        setSecret(created.id, password)
        created
      }
    }

  /** The account of this name, if the password is the right one. A wrong name and a wrong password
    * get the same answer, after the same work.
    */
  def login(name: String, password: String): Either[String, Account] =
    val found = if Protocol.validName(name) then find(name) else None
    val secret = found.flatMap { a =>
      query("SELECT secret FROM credential WHERE account = ? AND kind = 'password'", a.id)(
        _.getString(1)
      ).headOption
    }
    val time = now()
    val recent = failures.get(key(name)).filter((_, since) => time - since < FailureSeconds)
    if recent.exists((count, _) => count >= MaxFailures) then Left(TooManyFailures)
    else
      val right = password.length <= Passwords.MaxLength &&
        Passwords.verify(password, secret.getOrElse(dummy))
      if right && found.nonEmpty then
        failures.remove(key(name))
        Right(found.get)
      else
        // only for the names that have an account: the list cannot grow without end
        if found.nonEmpty then
          failures(key(name)) = recent.fold((1, time))((count, since) => (count + 1, since))
        Left(WrongLogin)

  // what a wrong name is checked against: the same work as for a real account
  private lazy val dummy = Passwords.hash("no account has this password", random, cost)

  /** For the administrator: a new password for an account. False if there is no such account. */
  def setPassword(name: String, password: String): Boolean =
    require(Passwords.problem(password).isEmpty, Passwords.problem(password).getOrElse(""))
    find(name).exists { a =>
      transaction(setSecret(a.id, password))
      failures.remove(key(name))
      true
    }

  /** For the administrator: the account and its games go away. False if there is no such account.
    */
  def delete(name: String): Boolean =
    find(name).exists(a => update("DELETE FROM account WHERE id = ?", a.id) == 1)

  /** A game ended: the points of its players are given out again (see `Atp`), and the game goes
    * into their history. Nothing changes if the game does not count.
    *
    * @param players
    *   the accounts of the players, and the levels that each one won
    * @param replay
    *   the name of the replay of the game, if the server keeps one
    * @return
    *   the rankings before and after, in the order of the players; empty if the game does not count
    */
  def record(
      players: Vector[(Long, Int)],
      replay: Option[String],
      levels: Int
  ): Vector[RankChange] =
    require(players.map(_._1).distinct.length == players.length)
    transaction {
      val accounts = players.flatMap((id, _) => byId(id))
      val after =
        if accounts.length != players.length then None
        else Atp.settle(accounts.map(_.record), players.map(_._2))
      after.fold(Vector.empty[RankChange]) { records =>
        update(
          "INSERT INTO game (ended, replay, levels) VALUES (?, ?, ?)",
          now(),
          replay.orNull,
          levels
        )
        val game = query("SELECT last_insert_rowid()")(_.getLong(1)).head
        for ((a, (_, wins)), record) <- accounts.zip(players).zip(records) yield
          update(
            "INSERT INTO game_player (game, account, wins, stake, score, ranking) " +
              "VALUES (?, ?, ?, ?, ?, ?)",
            game,
            a.id,
            wins,
            a.record.ranking,
            record.scores.last,
            record.ranking
          )
          update(
            "UPDATE account SET scores = ?, games = ? WHERE id = ?",
            record.scores.mkString(","),
            record.games,
            a.id
          )
          RankChange(a.name, a.record.points, record.points)
      }
    }

  /** The ranking list: the official rankings first, the best first; then the players with less than
    * 10 games.
    */
  def standings(limit: Int): Vector[Standing] =
    query("SELECT * FROM account")(account)
      .sortBy(a => (!a.record.official, -a.record.ranking, key(a.name)))
      .take(limit)
      .map(a => Standing(a.name, a.record.points, a.record.games))

  /** The last games of a player, the latest first. */
  def games(name: String, limit: Int): Vector[PlayedGame] =
    find(name).fold(Vector.empty[PlayedGame]) { a =>
      query(
        "SELECT g.ended, g.replay, p.wins, p.score, p.ranking FROM game_player p " +
          "JOIN game g ON g.id = p.game WHERE p.account = ? ORDER BY g.id DESC LIMIT ?",
        a.id,
        limit
      ) { rows =>
        PlayedGame(
          rows.getLong(1),
          Option(rows.getString(2)),
          rows.getInt(3),
          (rows.getInt(4) + Atp.Point / 2) / Atp.Point,
          (rows.getInt(5) + Atp.Point / 2) / Atp.Point
        )
      }
    }

  /** A copy of the whole database in another file, made while the server runs. */
  def backup(to: String): Unit = update("VACUUM INTO ?", to)

  override def close(): Unit = connection.close()

object AccountStore:
  val SchemaVersion = 1
  val MaxAccounts = 5000

  /** the wrong passwords that an account takes within `FailureSeconds` */
  val MaxFailures = 5
  val FailureSeconds = 60

  val WrongLogin = "wrong name or password"
  val TooManyFailures = "too many wrong passwords: wait a minute"

  /** Two names with the same key are the same name: the case of the letters does not count. */
  def key(name: String): String = name.toLowerCase(Locale.ROOT)

  /** The names of the bots are not for accounts. */
  val Reserved: Set[String] = GameSetup.DefaultNames.map(key).toSet
