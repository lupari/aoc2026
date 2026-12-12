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

  // The solution to time, as day.part: 11.2 is Day11.partTwo(). No defaults: the parts come from
  // the command line, which "sbt benchmark" fills in with every part the chosen days have.
  @Param(Array())
  var part: String = scala.compiletime.uninitialized

  private var solve: () => Any = scala.compiletime.uninitialized

  @Setup
  def setup(): Unit =
    val (day, method) = part match
      case s"$day.1" => (day, "partOne")
      case s"$day.2" => (day, "partTwo")
      case _         => throw IllegalArgumentException(s"Expected day.part, such as 11.2: $part")
    val dayClass  = Class.forName(s"Day$day$$")
    val dayObject = dayClass.getField("MODULE$").get(null)
    val solution  = dayClass.getMethod(method)
    solve = () => solution.invoke(dayObject)

  // Returning the result hands it to JMH, so the JIT cannot skip the work
  @Benchmark def solution(): Any = solve()
