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
    Test / fork := true,
    run / fork := true,
    run / baseDirectory := (ThisBuild / baseDirectory).value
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
    web := Def.taskDyn {
      val base = (ThisBuild / baseDirectory).value
      val out = target.value / "web"
      val packs = Seq("images" -> "image", "levels" -> "levels", "sounds" -> "sounds")
        .map { case (pack, dir) => s"${out / s"$pack.pack"} ${base / "assets" / dir}" }
        .mkString(" ")
      Def.task {
        (packer / Compile / runMain)
          .toTask(" org.bruchez.olivier.xblast.packer.PackMain " + packs)
          .value
        (Compile / fastLinkJS).value
        val js = (Compile / fastLinkJS / scalaJSLinkerOutputDirectory).value
        IO.copyFile(js / "main.js", out / "main.js")
        if ((js / "main.js.map").exists) IO.copyFile(js / "main.js.map", out / "main.js.map")
        IO.copyFile(baseDirectory.value / "index.html", out / "index.html")
        IO.copyFile(baseDirectory.value / "style.css", out / "style.css")
        streams.value.log.info(s"Browser client written to $out")
        out
      }
    }.value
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
