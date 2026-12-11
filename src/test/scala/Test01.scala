import org.scalatest.*

class Test01 extends flatspec.AnyFlatSpec with matchers.should.Matchers:

  val example: List[Int] =
    List(57, 57, 55, 57, 76, 78, 57, 45, 43, 78, 43, 76, 43, 78, 57, 45, 57, 76, 43, 43, 76)

  it should "calculate correct result for the example" in {
    Day01.mostCommon(example) should be(186276)
    Day01.leastCommon(example) should be(193050)
  }

  it should "calculate correct result" in {
    Day01.partOne() should be(208811148)
    Day01.partTwo() should be(36672000)
  }
