name := "aoc2026"

version := "0.1"

ThisBuild / scalaVersion := "3.7.4"

ThisBuild / resolvers += "jitpack" at "https://jitpack.io"

ThisBuild / scalacOptions += "-deprecation"

libraryDependencies += "com.github.lupari" % "aoc-lib" % "2.0.0"

libraryDependencies += "org.scalatest" %% "scalatest" % "3.2.19" % "test"

lazy val root = project.in(file("."))

// JMH benchmarks for one day: sbt "bench/Jmh/run -p day=11"
lazy val bench = project
  .dependsOn(root)
  .enablePlugins(JmhPlugin)

// JMH benchmarks: sbt benchmark [day...] [JMH options], e.g. sbt "benchmark 4 10 -i 10".
// Without days, it runs every day that has a DayNN.scala.
lazy val benchmark = inputKey[Unit]("Runs the JMH benchmarks for the given days, or for all days")

benchmark := Def.inputTaskDyn {
  val args                 = Def.spaceDelimited("[day...] [JMH options]").parsed
  val (chosen, jmhOptions) = args.span(_.forall(_.isDigit))
  val allDays = ((Compile / scalaSource).value * "Day*.scala").get().map(_.base.stripPrefix("Day")).sorted
  val days    = if (chosen.isEmpty) allDays else chosen.map(day => f"${day.toInt}%02d")
  (bench / Jmh / run).toTask(s" -p day=${days.mkString(",")} ${jmhOptions.mkString(" ")}")
}.evaluated
