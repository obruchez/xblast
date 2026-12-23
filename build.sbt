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

/** Compares the simulation with the traces of the original game (see oracle/README.md). */
lazy val fidelity = project
  .in(file("fidelity"))
  .dependsOn(sim.jvm)
  .settings(commonSettings)
  .settings(
    name := "xblast-fidelity",
    Test / fork := true,
    Test / baseDirectory := (ThisBuild / baseDirectory).value
  )

lazy val root = project
  .in(file("."))
  .aggregate(sim.jvm, sim.js, fidelity)
  .settings(name := "xblast", publish / skip := true)
