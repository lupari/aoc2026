import aoclib.Input

object Day02:

  val colors: Seq[Char]             = "roygbv"
  def parse(code: String): Seq[Int] = code.map(colors.indexOf)

  val program: Seq[Int] = parse(Input("day02.txt").asString)

  def distance(steps: Seq[Int]): Int =
    (0 +: steps).zip(steps).map((cur, next) =>
      Math.floorMod(next - cur - 1, colors.length) + 1
    ).sum

  def reordered(steps: Seq[Int]): Seq[Int] = steps.sortBy(c => Math.floorMod(-c, colors.length))

  def partOne(): Int = distance(program)
  def partTwo(): Int = distance(reordered(program))
