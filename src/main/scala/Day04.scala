import aoclib.Input

import scala.collection.mutable

object Day04:

  val barcodes: List[String] = Input("day04.txt").asList

  // Positions and characters of the code, leaving out the unknown ones
  def known(code: String): List[(Int, Char)] =
    code.zipWithIndex.collect { case (c, i) if c != '?' => i -> c }.toList

  // Whether all known characters at the same position within the period agree. A wrong period
  // usually clashes within a few hundred characters, so stopping at the first clash saves most work.
  def fitsPeriod(known: List[(Int, Char)], p: Int): Boolean =
    val seen = mutable.Map.empty[Int, Char]
    known.forall((i, c) => seen.getOrElseUpdate(i % p, c) == c)

  def minInstructions(code: String): Int =
    val chars = known(code)
    Iterator.from(1).find(fitsPeriod(chars, _)).get

  def separately(barcodes: List[String]): Int = barcodes.map(minInstructions).sum
  def joined(barcodes: List[String]): Int     = minInstructions(barcodes.mkString)

  def partOne(): Int = separately(barcodes)
  def partTwo(): Int = joined(barcodes)
