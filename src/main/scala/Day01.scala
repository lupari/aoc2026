import aoclib.Input

object Day01:

  val inventory: List[Int] = Input("day01.txt").asList.map(_.toInt)

  def productOf(inventory: List[Int])(slice: Seq[(Int, Int)] => Seq[(Int, Int)]): Int =
    slice(
      inventory
        .groupMapReduce(identity)(_ => 1)(_ + _)
        .toSeq
        .sortBy { case (value, count) => (count, value) }
    ).map(_._1).product

  def mostCommon(inventory: List[Int]): Int  = productOf(inventory)(_.takeRight(3))
  def leastCommon(inventory: List[Int]): Int = productOf(inventory)(_.take(3))

  def partOne(): Int = mostCommon(inventory)
  def partTwo(): Int = leastCommon(inventory)
