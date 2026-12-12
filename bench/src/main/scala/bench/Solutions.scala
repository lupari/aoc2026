package bench

import java.util.concurrent.TimeUnit

import org.openjdk.jmh.annotations.*

// Times each day's solutions: sbt benchmark, or e.g. sbt "benchmark 11" (see build.sbt)
//
// JMH needs this class in a package, and code in a package cannot refer to the Day objects in the
// default package, so setup looks the day up by name. Using a Day object reads and parses its input
// the first time, which also happens in setup, so the measurements cover solving only.
@State(Scope.Benchmark)
@BenchmarkMode(Array(Mode.AverageTime))
@OutputTimeUnit(TimeUnit.MILLISECONDS)
@Fork(1)
@Warmup(iterations = 5, time = 1)
@Measurement(iterations = 5, time = 1)
class Solutions:

  // No defaults: the days come from the command line, which "sbt benchmark" fills in
  @Param(Array())
  var day: String = scala.compiletime.uninitialized

  private var solutions: Map[String, () => Any] = scala.compiletime.uninitialized

  @Setup
  def setup(): Unit =
    val dayClass  = Class.forName(s"Day$day$$")
    val dayObject = dayClass.getField("MODULE$").get(null)
    // A day may have only one part; sbt benchmark asks for partTwo only from days that have one
    solutions = dayClass.getMethods.toList.collect {
      case method if Set("partOne", "partTwo")(method.getName) =>
        method.getName -> (() => method.invoke(dayObject))
    }.toMap

  // Returning the result hands it to JMH, so the JIT cannot skip the work
  @Benchmark def partOne(): Any = solutions("partOne")()
  @Benchmark def partTwo(): Any = solutions("partTwo")()
