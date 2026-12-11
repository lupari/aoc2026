import aoclib.Input
import scala.annotation.tailrec

object Day08:

  case class Params(seed: String, start: Long, length: Int)
  def parse(lines: List[String]): Params =
    val values = lines.map { case s"$_: $value" => value }
    Params(values.head, values.tail.head.toLong, values.last.toInt)

  val params: Params = parse(Input("day08.txt").asList)

  def password(p: Params): String =
    // Length of the pwd after n steps
    def lengthAfter(n: Long): Long = p.seed.length + n * (n + 1) / 2

    // Every letter past the seed is a reversed copy of an earlier one
    // so follow it back until it lands in the seed
    @tailrec
    def letterAt(i: Long): Char =
      if i < p.seed.length then p.seed(i.toInt)
      else
        val n      = Iterator.from(1).find(lengthAfter(_) > i).get
        val offset = i - lengthAfter(n - 1)
        letterAt(2 * n - 2 - offset)

    (0 until p.length).map(k => letterAt(p.start - 1 + k)).mkString

  def muchLater(p: Params): Params = p.copy(start = p.start + 1e14.toLong)

  def partOne(): String = password(params)
  def partTwo(): String = password(muchLater(params))
