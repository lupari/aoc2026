import aoclib.Graphs.bfs
import aoclib.Input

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

  def press(buttons: List[Button])(value: Int): List[Int] = buttons.map(_(value))

  def withinThreePresses(buttons: List[Button]): Int =
    bfs.traverse(0, maxDepth = 3)(press(buttons)).keySet.sum

  def withinFourDigits(buttons: List[Button]): Int =
    bfs.traverse(0)(press(buttons)(_).filter(_.toString.length <= 4)).keySet.sum

  def partOne(): Int = withinThreePresses(buttons)
  def partTwo(): Int = withinFourDigits(buttons)
