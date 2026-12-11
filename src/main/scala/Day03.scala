import aoclib.GridExtensions.*
import aoclib.Input
import aoclib.Points.Point

object Day03:

  def parse(map: Grid[Char]): Set[Point] = map.collect { case (p, '#') => p }.toSet

  val trees: Set[Point] = parse(Input("day03.txt").asGrid)

  def countSquares(trees: Set[Point])(allowed: Point => Boolean): Int =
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

  def uprightSquares(trees: Set[Point]): Int = countSquares(trees)(_.y == 0)
  def allSquares(trees: Set[Point]): Int     = countSquares(trees)(_ => true)

  def partOne(): Int = uprightSquares(trees)
  def partTwo(): Int = allSquares(trees)
