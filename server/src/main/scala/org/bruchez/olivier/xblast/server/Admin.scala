package org.bruchez.olivier.xblast.server

import java.io.{BufferedReader, InputStreamReader, PrintStream}
import java.nio.file.{Files, Paths}
import java.time.Instant

/** The accounts from the command line, for the administrator of a server (there is no page for
  * this):
  *
  * {{{
  * sbt "server/runMain org.bruchez.olivier.xblast.server.Admin FILE list"
  * }}}
  *
  *   - `list`: all the accounts with their ranking
  *   - `games NAME`: the last games of a player
  *   - `password NAME`: a new password for an account; it is read from the input, not from the
  *     command line
  *   - `delete NAME`: the account and its place in the games go away
  *   - `backup TO`: a copy of the whole database in another file
  *
  * The file is the one of `XBLAST_ACCOUNTS`. It can be used while the server runs; a server that
  * runs sees a deleted account again only when it starts the next time.
  */
object Admin:

  val Usage = "Admin FILE list | games NAME | password NAME | delete NAME | backup TO"

  /** Runs one command.
    *
    * @param line
    *   reads one line of the input: the new password
    * @return
    *   the exit code: 0 if the command did what it says
    */
  def run(args: Seq[String], line: () => String, out: PrintStream): Int =
    args match
      case Seq(file, rest*) if rest.nonEmpty && !Files.isRegularFile(Paths.get(file)) =>
        out.println(s"there is no database file $file")
        1
      case Seq(file, rest*) if rest.nonEmpty =>
        val store = new AccountStore(file, () => System.currentTimeMillis / 1000)
        try
          rest match
            case Seq("list") =>
              val all = store.standings(AccountStore.MaxAccounts)
              for s <- all do
                val official = if s.official then "" else " (not official)"
                out.println(f"${s.points}%6d  ${s.games}%4d games  ${s.name}$official")
              out.println(s"${all.length} accounts")
              0
            case Seq("games", name) =>
              val games = store.games(name, 50)
              for g <- games do
                val replay = g.replay.getOrElse("no replay")
                val time = Instant.ofEpochSecond(g.ended)
                out.println(
                  f"$time  ${g.wins}%2d levels  ${g.score}%6d points  ranking ${g.after}%6d  $replay"
                )
              out.println(s"${games.length} games")
              0
            case Seq("password", name) =>
              val password = Option(line()).getOrElse("")
              Passwords.problem(password) match
                case Some(why) =>
                  out.println(why)
                  1
                case None =>
                  if store.setPassword(name, password) then
                    out.println(s"$name has a new password")
                    0
                  else
                    out.println(s"there is no account $name")
                    1
            case Seq("delete", name) =>
              if store.delete(name) then
                out.println(s"the account $name is gone")
                0
              else
                out.println(s"there is no account $name")
                1
            case Seq("backup", to) =>
              if Files.exists(Paths.get(to)) then
                out.println(s"$to is there already")
                1
              else
                store.backup(to)
                out.println(s"the copy is in $to")
                0
            case _ =>
              out.println(Usage)
              2
        finally store.close()
      case _ =>
        out.println(Usage)
        2

  def main(args: Array[String]): Unit =
    // a password that is typed is not shown, when there is a terminal
    val line = () =>
      Option(System.console()) match
        case Some(console) => Option(console.readPassword("New password: ")).fold("")(String(_))
        case None          => new BufferedReader(new InputStreamReader(System.in)).readLine()
    sys.exit(run(args.toSeq, line, System.out))
