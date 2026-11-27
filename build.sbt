ThisBuild / scalaVersion := "3.3.3"

lazy val helloScala = project in file("hello-scala")
lazy val parallelism = project in file("01_parallelism")
lazy val runner = project in file("23_runner")
lazy val n04StateEventLogs = (project in file("n04_state_event_logs"))
  .settings(
    libraryDependencies += "org.scalatest" %% "scalatest" % "3.2.19" % Test
  )