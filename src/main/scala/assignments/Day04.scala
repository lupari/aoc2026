package assignments

import lib.Input

object Day04:

  val barcodes: List[String] = Input("day04.txt").asList

  def fitsPeriod(code: String, p: Int): Boolean =
    val known = code.indices.collect { case i if code(i) != '?' => i % p -> code(i) }.toSet
    known.size == known.map(_._1).size

  def minInstructions(code: String): Int =
    Iterator.from(1).find(fitsPeriod(code, _)).get

  def partOne(): Int = barcodes.map(minInstructions).sum
  def partTwo(): Int = minInstructions(barcodes.mkString)
