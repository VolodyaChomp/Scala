ThisBuild / scalaVersion := "3.3.3"

lazy val root = (project in file("."))
  .settings(
    name := "smart-parcel-locker",
    libraryDependencies += "org.scalatest" %% "scalatest" % "3.2.19" % Test
  )