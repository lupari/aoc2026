import org.scalatest.*

class Test11 extends flatspec.AnyFlatSpec with matchers.should.Matchers:

  val example: Day11.Program = List(
    "acc = acc + 48 if acc < 460",
    "acc = 1538 - acc",
    "acc = 2109 - acc if acc > 1055",
    "acc = acc + 513",
    "acc = acc + -8 if acc > 1554",
    "acc = 3937 - acc",
    "acc = 4773 - acc if acc > 2385",
    "acc = acc + 1 if acc > 2380",
    "acc = 4765 - acc if acc < 2382",
    "acc = acc + -1 if acc < 2384",
    "acc = 4769 - acc if acc < 2385",
    "acc = acc + -359"
  ).map(Day11.parse)

  it should "calculate correct result for the example" in {
    Day11.run(example, 2026) should be(3545L)
    Day11.countInputs(example, 2026) should be(40L)
  }

  it should "calculate correct result" in {
    Day11.partOne() should be(5680816L)
    Day11.partTwo() should be(170447164030312L)
  }
