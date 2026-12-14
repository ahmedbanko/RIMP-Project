ThisBuild / version := "0.1.0-SNAPSHOT"

ThisBuild / scalaVersion := "2.13.15"

lazy val root = (project in file("."))
  .settings(
    name := "RIMP-Project",
    assembly / mainClass := Some("RIMP"),
    assembly / assemblyJarName := "RIMP.jar"
  )

// Web playground: compiles the same interpreter sources to JavaScript.
// Build with `sbt buildPlayground`, which writes docs/rimp.js.
lazy val playground = (project in file("playground"))
  .enablePlugins(ScalaJSPlugin)
  .settings(
    name := "RIMP-Playground",
    Compile / unmanagedSourceDirectories +=
      (root / baseDirectory).value / "src" / "main" / "scala" / "rimp"
  )

lazy val buildPlayground = taskKey[Unit]("Builds the web playground into docs/")

buildPlayground := {
  val report = (playground / Compile / fullLinkJS).value
  val dir = (playground / Compile / fullLinkJS / scalaJSLinkerOutputDirectory).value
  val js = dir / report.data.publicModules.head.jsFileName
  IO.copyFile(js, baseDirectory.value / "docs" / "rimp.js")
}

libraryDependencies += "org.scalatest" %% "scalatest" % "3.2.15" % Test
libraryDependencies += "org.scalatestplus" %% "scalacheck-1-17" % "3.2.15.0" % "test"
libraryDependencies += "org.scalacheck" %% "scalacheck" % "1.17.0" % "test"
