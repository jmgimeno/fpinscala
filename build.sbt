name := "fpinscala"

ThisBuild / scalaVersion := "3.10.1"

ThisBuild / githubWorkflowBuild := Seq(WorkflowStep.Sbt(name = Some("Build project"), commands = List("Test / compile")))

ThisBuild / githubWorkflowJavaVersions := Seq(JavaSpec.temurin("25"))

ThisBuild / scalacOptions ++= List("-feature", "-deprecation", "-Xkind-projector:underscores", "-source:future")

ThisBuild / libraryDependencies += "org.scalameta" %% "munit" % "1.3.6" % Test
