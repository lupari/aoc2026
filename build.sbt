name := "aoc2026"

version := "0.1"

ThisBuild / scalaVersion := "3.7.4"

ThisBuild / resolvers += "jitpack" at "https://jitpack.io"

ThisBuild / scalacOptions += "-deprecation"

libraryDependencies += "com.github.lupari" % "aoc-lib" % "3.0.0"

libraryDependencies += "org.scalatest" %% "scalatest" % "3.2.19" % "test"

lazy val root = project.in(file("."))

// JMH benchmarks for given parts, as day.part: sbt "bench/Jmh/run -p part=11.1,11.2"
lazy val bench = project
  .dependsOn(root)
  .enablePlugins(JmhPlugin)

// JMH benchmarks: sbt benchmark [day...] [JMH options], e.g. sbt "benchmark 4 10 -i 10".
// Without days, it runs every day that has a DayNN.scala.
lazy val benchmark = inputKey[Unit]("Runs the JMH benchmarks for the given days, or for all days")

benchmark := Def.inputTaskDyn {
  val args                 = Def.spaceDelimited("[day...] [JMH options]").parsed
  val (chosen, jmhOptions) = args.span(_.forall(_.isDigit))
  val sources              = (Compile / scalaSource).value
  val allDays              = (sources * "Day*.scala").get().map(_.base.stripPrefix("Day")).sorted
  val days                 = if (chosen.isEmpty) allDays else chosen.map(day => f"${day.toInt}%02d")
  // Every part the days have, as day.part: 11.1 for Day11.partOne. Not every day has a second part.
  val parts = for {
    day         <- days
    (method, n) <- Seq("partOne" -> 1, "partTwo" -> 2)
    if IO.read(sources / s"Day$day.scala").contains(s"def $method")
  } yield s"$day.$n"
  (bench / Jmh / run).toTask(s" -p part=${parts.mkString(",")} ${jmhOptions.mkString(" ")}")
}.evaluated
