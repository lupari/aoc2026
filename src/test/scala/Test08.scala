import org.scalatest.*

class Test08 extends flatspec.AnyFlatSpec with matchers.should.Matchers:

  it should "calculate correct result for the example" in {
    val example = Day08.parse(List("Seed: abcde", "Password start: 60", "Password length: 8"))
    Day08.password(example) should be("dceacbed")
    Day08.password(Day08.muchLater(example)) should be("edebcaac")
  }

  it should "calculate correct result" in {
    Day08.partOne() should be("ktwbdknvwtcdktwb")
    Day08.partTwo() should be("dctnvwwtkdctnvdb")
  }
