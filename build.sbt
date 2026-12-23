ThisBuild / scalaVersion := "3.9.0"
ThisBuild / version := "0.1.0"
ThisBuild / organization := "org.bruchez.olivier"
ThisBuild / scalacOptions ++= Seq("-deprecation", "-feature", "-unchecked", "-Wunused:all")

val munitVersion = "1.3.6"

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

lazy val root = project
  .in(file("."))
  .aggregate(sim.jvm, sim.js, media.jvm, media.js, fidelity)
  .settings(name := "xblast", publish / skip := true)
