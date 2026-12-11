import org.scalatest.*

class Test10 extends flatspec.AnyFlatSpec with matchers.should.Matchers:

  val example: List[Day10.Region] = Day10.parse(
    """###################
      |#@#...#@....#@....#
      |#.#.#.#.###.#.#####
      |#...#.#.#.#.#.#...#
      |#.#####.#.#.#.#.#.#
      |#....S#...#S#...#S#
      |###################
      |
      |#########################
      |#@..#.#@....#@..#.#@....#
      |#.###.#.#####.#.#.#####.#
      |#.....#.#...#.#.#.#.#...#
      |#####.#.#.###.###.#.#.###
      |#....S#....S#....S#....S#
      |#########################
      |
      |#########################
      |#@..#...#@....#.#@......#
      |#.#.#.#.#.#####.#.#.#####
      |#.#...#.#.#.....#.#.....#
      |#.#######.#.###.#.#####.#
      |#...#...#.#...#.#.#...#.#
      |#.#.#.###.###.#.#.###.#.#
      |#.#....S#.....#S#...#..S#
      |#########################""".stripMargin
  )

  it should "calculate correct result for the example" in {
    Day10.productOfIndividually(example) should be(48384L)
    Day10.productOfBroadcast(example) should be(21L * 16 * 34)
  }

  it should "calculate correct result" in {
    Day10.partOne() should be(35693199360L)
    Day10.partTwo() should be(881654400L)
  }
