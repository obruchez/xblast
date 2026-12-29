package org.bruchez.olivier.xblast.server

import java.nio.file.Paths
import java.security.SecureRandom

/** Starts the server. Its settings come from the environment:
  *
  *   - `XBLAST_HOST`: the address to listen on (127.0.0.1)
  *   - `XBLAST_PORT`: the port (8787)
  *   - `XBLAST_LEVELS`: the directory of the level files (assets/levels)
  *   - `XBLAST_WEB`: a directory with the files of the browser client, to give them out too
  *   - `XBLAST_ORIGINS`: the sites whose pages may connect, with commas between them; without it,
  *     any site
  *   - `XBLAST_REPLAYS`: a directory to keep the replays of the matches in; without it, no replays
  *   - `XBLAST_ACCOUNTS`: the database file of the accounts and the rankings; without it, everybody
  *     is a guest
  *   - `XBLAST_JOURNAL`: a file for the journal of the server (who came, what matches were played:
  *     names, no address); without it, no journal
  *   - `XBLAST_PROXY`: 1 if the server is behind a proxy that nobody can go around: the address of
  *     a client is then the one that the proxy gives in `X-Forwarded-For`
  *   - `XBLAST_PER_ADDRESS`: the connections that one address can have at the same time (16)
  */
object Main:
  def main(args: Array[String]): Unit =
    def env(name: String): Option[String] = sys.env.get(name).map(_.trim).filter(_.nonEmpty)
    val replays = env("XBLAST_REPLAYS").map(directory => new ReplayStore(Paths.get(directory)))
    val config = NetServer.Config(
      replays = replays,
      host = env("XBLAST_HOST").getOrElse("127.0.0.1"),
      port = env("XBLAST_PORT").fold(8787)(_.toInt),
      origins = env("XBLAST_ORIGINS").fold(Set.empty[String])(_.split(',').map(_.trim).toSet),
      web = env("XBLAST_WEB").map(Paths.get(_)),
      proxied = env("XBLAST_PROXY").contains("1"),
      perAddress = env("XBLAST_PER_ADDRESS").fold(16)(_.toInt)
    )
    val levels = LevelSet.read(Paths.get(env("XBLAST_LEVELS").getOrElse("assets/levels")))
    require(levels.size > 0, "no level can be read")
    val random = new SecureRandom()
    // the answers of the accounts go to the thread of the hub, which the network server has
    var post: Runnable => Unit = _.run()
    val accounts = env("XBLAST_ACCOUNTS").map { file =>
      val store = new AccountStore(file, () => System.currentTimeMillis / 1000, random)
      new AccountService(store, task => post(task))
    }
    val journal = env("XBLAST_JOURNAL").map(file => new Journal(Paths.get(file)))
    journal.foreach(_.write(Event.Started))
    val hub = new Hub(
      levels,
      () => random.nextInt(),
      keep = replays.map(store => store.save),
      accounts = accounts,
      tell = event => journal.foreach(_.write(event))
    )
    val net = new NetServer(hub, config)
    post = net.post
    sys.addShutdownHook(accounts.foreach(_.close()))
    net.start()
    println(s"XBlast server: ${levels.size} levels, ws://${config.host}:${net.port}/ws")
    net.join()
