import org.scalatest.*
import assignments.Day03

class Test03 extends flatspec.AnyFlatSpec with matchers.should.Matchers:

  it should "calculate correct answer" in {
    Day03.partOne() should be(316)
    Day03.partTwo() should be(1273)
  }
