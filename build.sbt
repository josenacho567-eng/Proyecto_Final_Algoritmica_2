val scala3Version = "3.10.1"

lazy val root = project
  .in(file("."))
  .settings(
    name := "proyectofinal",
    version := "0.1.0-SNAPSHOT",

    scalaVersion := scala3Version,

    libraryDependencies ++= Seq(
      "org.scalafx" %% "scalafx" % "23.0.1-R34",
      "org.scalameta" %% "munit" % "1.3.6" % Test
    ),
    Compile / run / fork := true
  )
