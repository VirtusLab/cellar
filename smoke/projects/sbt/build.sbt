lazy val `smoke-app` = (project in file("."))
  .settings(
    scalaVersion := "3.8.1",
    libraryDependencies += "org.scalameta" %% "munit" % "1.3.7" % Test
  )
