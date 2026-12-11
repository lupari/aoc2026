import org.scalatest.*

class Test09 extends flatspec.AnyFlatSpec with matchers.should.Matchers:

  it should "calculate correct result for the example" in {
    val example = Day09.parse(
      List(
        "F7F-.....7",
        "|||F..|L..",
        "..||FJL-..",
        "...LJF-..J",
        "L..7#L..-7",
        "F..JF-.F7|",
        "|F7#L..|||",
        "|||F...JLJ",
        "||||..---7",
        "LJLJL----J"
      )
    )
    example.solve(singleLoop = false) should be(1853455L)
    example.solve(singleLoop = true) should be(2663193L)
  }

  it should "calculate correct result" in {
    Day09.partOne() should be(7917554176L)
    Day09.partTwo() should be(8650695882L)
  }
