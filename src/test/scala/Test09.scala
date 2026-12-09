import org.scalatest.*
import assignments.Day09

class Test09 extends flatspec.AnyFlatSpec with matchers.should.Matchers:

  it should "calculate correct result" in {
    Day09.partOne() should be(7917554176L)
    Day09.partTwo() should be(8650695882L)
  }
