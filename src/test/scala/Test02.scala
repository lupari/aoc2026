import org.scalatest.*
import assignments.Day02

class Test02 extends flatspec.AnyFlatSpec with matchers.should.Matchers:

  it should "calculate correct answer" in {
    Day02.partOne() should be(3384)
    Day02.partTwo() should be(5587)
  }
