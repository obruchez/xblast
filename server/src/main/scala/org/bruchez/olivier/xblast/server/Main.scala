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
      web = env("XBLAST_WEB").map(Paths.get(_))
    )
    val levels = LevelSet.read(Paths.get(env("XBLAST_LEVELS").getOrElse("assets/levels")))
    require(levels.size > 0, "no level can be read")
    val random = new SecureRandom()
    val hub = new Hub(levels, () => random.nextInt(), keep = replays.map(store => store.save))
    val net = new NetServer(hub, config)
    net.start()
    println(s"XBlast server: ${levels.size} levels, ws://${config.host}:${net.port}/ws")
    net.join()
