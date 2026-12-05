package assignments

import lib.Graphs.bfs
import lib.Input

object Day05:

  type Button = Int => Int

  def parseButton(label: String): Button =
    label match
      case "oct"     => v => Integer.toOctalString(v).toInt
      case "bksp"    => _ / 10
      case s"*$a"    => _ * a.toInt
      case s"/$a"    => _ / a.toInt
      case s"$a->$b" => v => v.toString.replace(a, b).toInt
      case digits => v => (v.toString + digits).toInt // "0" + "9" parses as 9

  def parseButtons(line: String): List[Button] =
    line.split(" ").toList.map { case s"[$label]" => parseButton(label) }

  val buttons: List[Button] = parseButtons(Input("day05.txt").asString)

  def press(value: Int): List[Int] = buttons.map(_(value))

  def partOne(): Int = bfs.traverse(0, maxDepth = 3)(press).keySet.sum
  def partTwo(): Int = bfs.traverse(0)(press(_).filter(_.toString.length <= 4)).keySet.sum
