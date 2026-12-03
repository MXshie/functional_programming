scalaVersion := "3.9.0"

lazy val root = project
  .in(file("."))
  .settings(
    name := "Leaderboard",
    libraryDependencies ++= Seq(
      "org.scalatest" %% "scalatest" % "3.2.19" % Test
    )
  )