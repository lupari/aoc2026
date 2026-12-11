import aoclib.Points.Point
import org.scalatest.*

class Test06 extends flatspec.AnyFlatSpec with matchers.should.Matchers:

  val example: Day06.Wiring =
    Day06.parseWiring(List("7-8", "6-9,8", "1-4,6", "5-7,6,2", "9-2,4", "3-1", "8-3"))

  it should "calculate correct result for the example" in {
    Day06.centerLight(example) should be(6)
    val anchors = Map(1 -> Point(11, 20), 2 -> Point(10, 22), 3 -> Point(12, 20))
    Day06.position(example, anchors, 7) should be("12,22")
  }

  it should "calculate correct result" in {
    Day06.partOne() should be(1313)
    Day06.partTwo() should be("46,56")
  }
