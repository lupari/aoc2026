name := "aoc2026"

version := "0.1"

ThisBuild / scalaVersion := "3.7.4"

ThisBuild / resolvers += "jitpack" at "https://jitpack.io"

ThisBuild / scalacOptions += "-deprecation"

libraryDependencies += "com.github.lupari" % "aoc-lib" % "3.0.0"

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
  val sources              = (Compile / scalaSource).value
  val allDays              = (sources * "Day*.scala").get().map(_.base.stripPrefix("Day")).sorted
  val days                 = if (chosen.isEmpty) allDays else chosen.map(day => f"${day.toInt}%02d")
  // Not every day has a second part, so partTwo runs only for those that do
  val twoPartDays = days.filter(day => IO.read(sources / s"Day$day.scala").contains("def partTwo"))
  def jmh(part: String, days: Seq[String]) =
    (bench / Jmh / run).toTask(
      s" Solutions.$part -p day=${days.mkString(",")} ${jmhOptions.mkString(" ")}"
    )
  if (twoPartDays.isEmpty) jmh("partOne", days)
  else Def.sequential(jmh("partOne", days), jmh("partTwo", twoPartDays))
}.evaluated
