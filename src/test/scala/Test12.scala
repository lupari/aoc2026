import org.scalatest.*

class Test12 extends flatspec.AnyFlatSpec with matchers.should.Matchers:

  val example: Map[Char, Day12.Room] = Day12.parse(
    """|Room "T":
      |
      |92tt9
      |2929t
      |TTt2T
      |ttt29
      |99t9t
      |
      |##.##
      |##..#
      |..#..
      |#...#
      |##.##
      |
      |
      |Room "t":
      |
      |t9tt9
      |9t2tt
      |t9t9t
      |tt22t
      |9tt29
      |
      |##.##
      |##..#
      |..#..
      |#..##
      |##.##
      |
      |
      |Room "9":
      |
      |92229
      |ttt9t
      |t2ttt
      |t9t29
      |9tt9t
      |
      |##.##
      |###.#
      |..#..
      |#.###
      |##.##
      |
      |
      |Room "2":
      |
      |92299
      |222t2
      |222t2
      |9t222
      |29229
      |
      |##.##
      |#..##
      |..#..
      |##..#
      |##.##
      |""".stripMargin
  )

  it should "calculate correct result for the example" in {
    Day12.fewestSteps(example, 0) should be(40L)
    Day12.fewestSteps(example, 1) should be(222L)
    Day12.fewestSteps(example, 8) should be(19472200L)
  }

  it should "calculate correct result" in {
    Day12.partOne() should be(960368508048404L)
  }
