import org.scalatest.*
import assignments.Day07

class Test07 extends flatspec.AnyFlatSpec with matchers.should.Matchers:

  it should "calculate correct result" in {
    Day07.partOne() should be("16535,17531")
    Day07.partTwo() should be("13630,11827")
  }
