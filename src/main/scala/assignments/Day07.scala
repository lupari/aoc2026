package assignments

import lib.Input
import lib.LinearSystem.{Equation, solve}
import lib.Points.Point

object Day07:

  enum Rule:
    case At(name: String, position: Point)
    case Offset(name: String, delta: Point, from: String)
    case Between(name: String, a: String, b: String)

  import Rule.*

  def parsePoint(s: String): Point = s match
    case s"$x,$y" => Point(x.toInt, y.toInt)

  def parseRules(lines: List[String]): List[Rule] = lines.map {
    case s"$name is at $p"             => At(name, parsePoint(p))
    case s"$name is $d from $from"     => Offset(name, parsePoint(d), from)
    case s"$name is between $a and $b" => Between(name, a, b)
  }

  // Each rule is one linear equation per axis
  def equation(axis: Point => Int)(rule: Rule): Equation[String] = rule match
    case At(name, p)           => Equation(axis(p))(name -> 1)
    case Offset(name, d, from) => Equation(axis(d))(name -> 1, from -> -1)
    case Between(name, a, b)   => Equation(0)(name -> 2, a -> -1, b -> -1)

  // Positions of every location the rules determine
  def locate(rules: List[Rule]): Map[String, Point] =
    val xs = solve(rules.map(equation(_.x)))
    val ys = solve(rules.map(equation(_.y)))
    xs.keySet.intersect(ys.keySet).map(name => name -> Point(xs(name).toInt, ys(name).toInt)).toMap

  val positions: Map[String, Point] = locate(parseRules(Input("day07.txt").asList))

  def partOne(): String = positions("SHOVEL").mkString
  def partTwo(): String = positions("X").mkString
