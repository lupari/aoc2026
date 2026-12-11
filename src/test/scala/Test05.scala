import org.scalatest.*

class Test05 extends flatspec.AnyFlatSpec with matchers.should.Matchers:

  it should "calculate correct result for the example" in {
    val example = Day05.parseButtons("[9] [*9] [/2] [1->9] [oct] [bksp]")
    Day05.withinThreePresses(example) should be(4268)
    Day05.withinFourDigits(example) should be(35332647)
  }

  it should "calculate correct result" in {
    Day05.partOne() should be(26346)
    Day05.partTwo() should be(39894698)
  }
