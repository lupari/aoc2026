import org.scalatest.*
import assignments.Day10

class Test10 extends flatspec.AnyFlatSpec with matchers.should.Matchers:

  it should "calculate correct result" in {
    Day10.partOne() should be(35693199360L)
    Day10.partTwo() should be(881654400L)
  }
