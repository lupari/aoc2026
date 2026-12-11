import org.scalatest.*

class Test04 extends flatspec.AnyFlatSpec with matchers.should.Matchers:

  it should "calculate correct result for the examples" in {
    val partOneExample = List("rgbrgbrgbr", "?rv", "o??v???y", "??bg?v??", "??b?????", "???")
    Day04.separately(partOneExample) should be(16)

    val partTwoExample = List(
      "rro??",
      "?g",
      "?g???",
      "??r?????",
      "??g?",
      "??",
      "yy?v?o",
      "???v",
      "b?g??",
      "?y??v?or",
      "????r?o",
      "??",
      "?????",
      "?r??v?r"
    )
    Day04.joined(partTwoExample) should be(16)
  }

  it should "calculate correct result" in {
    Day04.partOne() should be(7931)
    Day04.partTwo() should be(1591)
  }
