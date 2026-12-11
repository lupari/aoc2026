import org.scalatest.*

class Test02 extends flatspec.AnyFlatSpec with matchers.should.Matchers:

  it should "calculate correct answer for the examples" in {
    Day02.distance(Day02.parse("obbvb")) should be(16)
    Day02.distance(Day02.reordered(Day02.parse("roygbvroygbvroygbv"))) should be(103)
  }

  it should "calculate correct answer" in {
    Day02.partOne() should be(3384)
    Day02.partTwo() should be(5587)
  }
