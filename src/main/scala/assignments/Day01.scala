package assignments

import lib.Input

object Day01:

  val inventory: List[Int] = Input("day01.txt").asList.map(_.toInt)

  def productOf(slice: Seq[(Int, Int)] => Seq[(Int, Int)]): Int =
    slice(
      inventory
        .groupMapReduce(identity)(_ => 1)(_ + _)
        .toSeq
        .sortBy { case (value, count) => (count, value) }
    ).map(_._1).product

  def partOne(): Int = productOf(_.takeRight(3))
  def partTwo(): Int = productOf(_.take(3))
