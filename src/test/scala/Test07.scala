import org.scalatest.*

class Test07 extends flatspec.AnyFlatSpec with matchers.should.Matchers:

  it should "calculate correct result for the example" in {
    val example = Day07.parseRules(
      List(
        "A is at 10606,13707",
        "B is +17,-161 from A",
        "C is -91,+60 from D",
        "E is at 10379,13888",
        "G is +0,-0 from H",
        "SHOVEL is between F and C",
        "F is at 9960,13817",
        "D is between E and B"
      )
    )
    Day07.locate(example)("SHOVEL").mkString should be("10185,13797")
  }

  it should "calculate correct result" in {
    Day07.partOne() should be("16535,17531")
    Day07.partTwo() should be("13630,11827")
  }
