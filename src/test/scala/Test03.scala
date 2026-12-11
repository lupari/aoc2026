import aoclib.GridExtensions.*
import org.scalatest.*

class Test03 extends flatspec.AnyFlatSpec with matchers.should.Matchers:

  def example(map: String) = Day03.parse(map.stripMargin.toGrid)

  it should "calculate correct answer for the examples" in {
    val evenlySpaced = example("""#.#.#
                                 |.....
                                 |#.#.#
                                 |.....
                                 |#.#.#""")
    Day03.uprightSquares(evenlySpaced) should be(5)

    val scattered = example("""#.###
                              |.##.#
                              |##.##
                              |.#.#.
                              |.##.#""")
    Day03.allSquares(scattered) should be(5)
  }

  it should "calculate correct answer" in {
    Day03.partOne() should be(316)
    Day03.partTwo() should be(1273)
  }
