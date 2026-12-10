import org.scalatest.*

class Test03 extends flatspec.AnyFlatSpec with matchers.should.Matchers:

  it should "calculate correct answer" in {
    Day03.partOne() should be(316)
    Day03.partTwo() should be(1273)
  }
