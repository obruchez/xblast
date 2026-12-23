import org.scalajs.linker.interface.ModuleKind

ThisBuild / scalaVersion := "3.9.0"
ThisBuild / version := "0.1.0"
ThisBuild / organization := "org.bruchez.olivier"
ThisBuild / scalacOptions ++= Seq("-deprecation", "-feature", "-unchecked", "-Wunused:all")

val munitVersion = "1.3.6"

val jettyVersion = "12.1.16"

lazy val commonSettings = Seq(
  libraryDependencies += "org.scalameta" %%% "munit" % munitVersion % Test,
  testFrameworks += new TestFramework("munit.Framework")
)

/** The rules of the game: no input or output, same results on the JVM and in the browser. */
lazy val sim = crossProject(JVMPlatform, JSPlatform)
  .crossType(CrossType.Pure)
  .in(file("sim"))
  .settings(commonSettings)
  .settings(
    name := "xblast-sim",
    Test / sourceGenerators += Def.task {
      val base = (ThisBuild / baseDirectory).value
      TestData.generate(
        (Test / sourceManaged).value,
        Seq(base / "assets" / "levels", base / "oracle" / "levels"),
        base / "oracle" / "sweep.sums",
        base / "oracle" / "golden",
        base / "oracle" / "golden-series"
      )
    }.taskValue
  )

/** Reads the image files of the original and gives them their colours, like the original. */
lazy val media = crossProject(JVMPlatform, JSPlatform)
  .crossType(CrossType.Pure)
  .in(file("media"))
  .dependsOn(sim)
  .settings(commonSettings)
  .settings(
    name := "xblast-media",
    Test / sourceGenerators += Def.task {
      val base = (ThisBuild / baseDirectory).value
      MediaTestData.generate(
        (Test / sourceManaged).value,
        base / "assets",
        base / "oracle" / "media.sums"
      )
    }.taskValue
  )

/** The messages between the server and the clients, and the match that both sides play from them:
  * no network in here.
  */
lazy val protocol = crossProject(JVMPlatform, JSPlatform)
  .crossType(CrossType.Pure)
  .in(file("protocol"))
  .dependsOn(sim % "compile->compile;test->test")
  .settings(commonSettings)
  .settings(name := "xblast-protocol")

/** The server: lobby, rooms and matches. */
lazy val server = project
  .in(file("server"))
  .dependsOn(protocol.jvm % "compile->compile;test->test")
  .settings(commonSettings)
  .settings(
    name := "xblast-server",
    publish / skip := true,
    libraryDependencies ++= Seq(
      "org.eclipse.jetty.websocket" % "jetty-websocket-jetty-server" % jettyVersion,
      "org.eclipse.jetty" % "jetty-slf4j-impl" % jettyVersion,
      // the accounts: a database file, and the hash of the passwords
      "org.xerial" % "sqlite-jdbc" % "3.55.0.0",
      "org.bouncycastle" % "bcprov-jdk18on" % "1.87"
    ),
    Compile / mainClass := Some("org.bruchez.olivier.xblast.server.Main"),
    Test / fork := true,
    run / fork := true,
    run / baseDirectory := (ThisBuild / baseDirectory).value,
    dist := {
      val base = (ThisBuild / baseDirectory).value
      val out = base / "target" / "dist"
      IO.delete(out)
      val jars = (Runtime / fullClasspathAsJars).value.map(_.data)
      jars.foreach(jar => IO.copyFile(jar, out / "lib" / jar.getName))
      IO.copyDirectory((client / webOpt).value, out / "web")
      IO.copyDirectory(base / "assets" / "levels", out / "levels")
      IO.copyFile(base / "COPYING", out / "COPYING")
      // the library of SQLite, out of its jar: a container whose files cannot be written has no
      // place where the jar could unpack it
      val sqlite = jars
        .find(_.getName.startsWith("sqlite-jdbc"))
        .getOrElse(sys.error("no jar of sqlite-jdbc"))
      val machines = Seq("amd64" -> "x86_64", "arm64" -> "aarch64")
      val entries = machines.map { case (_, machine) =>
        s"org/sqlite/native/Linux/$machine/libsqlitejdbc.so"
      }
      IO.withTemporaryDirectory { unpacked =>
        IO.unzip(sqlite, unpacked, new SimpleFilter(entries.contains))
        machines.zip(entries).foreach { case ((docker, _), entry) =>
          IO.copyFile(unpacked / entry, out / "native" / docker / "libsqlitejdbc.so")
        }
      }
      streams.value.log.info(s"Server files written to $out")
      out
    }
  )

/** Compares the Scala code with the results of the original game (see oracle/README.md). */
lazy val fidelity = project
  .in(file("fidelity"))
  .dependsOn(sim.jvm, media.jvm % "compile->compile;test->test")
  .settings(commonSettings)
  .settings(
    name := "xblast-fidelity",
    Test / fork := true,
    Test / baseDirectory := (ThisBuild / baseDirectory).value
  )

/** Writes the packs of files that the browser client loads (see `Pack`). */
lazy val packer = project
  .in(file("packer"))
  .dependsOn(media.jvm)
  .settings(name := "xblast-packer", publish / skip := true)

lazy val web = taskKey[File]("Builds the browser client and its data into client/target/web")

lazy val webOpt =
  taskKey[File]("Builds the browser client, with smaller code, into client/target/web-opt")

lazy val dist =
  taskKey[File]("Builds all the files of a server into target/dist: see deploy/README.md")

/** The files of the browser client: the code, the page, and the packs of images, levels and sounds.
  */
// where the source code of the game is: the page says it (GPL). Change it for a version of your own.
val sourceUrl = "https://github.com/obruchez/xblast"

/** The commit that the page is built from, as a link: empty if git does not know, or if files were
  * changed since the commit.
  */
def sourceVersion(base: File): String = {
  import scala.sys.process._
  def git(args: String*): Option[String] =
    scala.util.Try(Process("git" +: args, base).!!(ProcessLogger(_ => ())).trim).toOption
  (git("rev-parse", "HEAD"), git("status", "--porcelain")) match {
    case (Some(commit), Some("")) if commit.matches("[0-9a-f]{40}") =>
      s""" (version <a href="$sourceUrl/tree/$commit" rel="noopener">${commit.take(7)}</a>)"""
    case _ => ""
  }
}

def webFiles(optimized: Boolean) = Def.taskDyn {
  val base = (ThisBuild / baseDirectory).value
  val out = target.value / (if (optimized) "web-opt" else "web")
  val packs = Seq("images" -> "image", "levels" -> "levels", "sounds" -> "sounds")
    .map { case (pack, dir) => s"${out / s"$pack.pack"} ${base / "assets" / dir}" }
    .mkString(" ")
  val link = if (optimized) Compile / fullLinkJS else Compile / fastLinkJS
  Def.task {
    (packer / Compile / runMain)
      .toTask(" org.bruchez.olivier.xblast.packer.PackMain " + packs)
      .value
    link.value
    val js = (link / scalaJSLinkerOutputDirectory).value
    IO.copyFile(js / "main.js", out / "main.js")
    if (!optimized && (js / "main.js.map").exists)
      IO.copyFile(js / "main.js.map", out / "main.js.map")
    val page = IO
      .read(baseDirectory.value / "index.html")
      .replace("@SOURCE@", sourceUrl)
      .replace("@VERSION@", sourceVersion(base))
    IO.write(out / "index.html", page)
    IO.copyFile(baseDirectory.value / "style.css", out / "style.css")
    streams.value.log.info(s"Browser client written to $out")
    out
  }
}

/** The game in the browser: canvas, keyboard, Web Audio. */
lazy val client = project
  .in(file("client"))
  .enablePlugins(ScalaJSPlugin)
  .dependsOn(sim.js, media.js, protocol.js)
  .settings(commonSettings)
  .settings(
    name := "xblast-client",
    scalaJSUseMainModuleInitializer := true,
    scalaJSLinkerConfig ~= (_.withModuleKind(ModuleKind.NoModule)),
    libraryDependencies += "org.scala-js" %%% "scalajs-dom" % "2.8.1",
    web := webFiles(optimized = false).value,
    webOpt := webFiles(optimized = true).value
  )

lazy val root = project
  .in(file("."))
  .aggregate(
    sim.jvm,
    sim.js,
    media.jvm,
    media.js,
    protocol.jvm,
    protocol.js,
    server,
    fidelity,
    packer,
    client
  )
  .settings(name := "xblast", publish / skip := true)
