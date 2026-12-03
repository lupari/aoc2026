package assignments

import lib.GridExtensions.Grid
import lib.Input
import lib.Points.Point

object Day03:

  val map: Grid[Char]   = Input("day03.txt").asGrid
  val trees: Set[Point] = map.collect { case (p, '#') => p }.toSet

  def countSquares(allowed: Point => Boolean): Int =
    val squares =
      for
        p <- trees.toSeq
        q <- trees.toSeq
        side = q - p
        if side >= Point(1, 0) && allowed(side)
        normal = side.rotate(+270)
        if trees(p + normal) && trees(q + normal)
      yield (p, q)
    squares.size

  def partOne(): Int = countSquares(_.y == 0)
  def partTwo(): Int = countSquares(_ => true)
