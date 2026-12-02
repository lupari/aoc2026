package assignments

import lib.Input

object Day02:

  val colors: Seq[Char]  = "roygbv"
  val program: Seq[Int]  = Input("day02.txt").asString.map(colors.indexOf)

  def distance(steps: Seq[Int]): Int =
    (0 +: steps).zip(steps).map((cur, next) =>
      Math.floorMod(next - cur - 1, colors.length) + 1
    ).sum

  def partOne(): Int = distance(program)
  def partTwo(): Int = distance(program.sortBy(c => Math.floorMod(-c, colors.length)))
