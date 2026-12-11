import aoclib.Graphs.bfs
import aoclib.Input
import aoclib.Points.Point

object Day06:

  type Wiring = Map[Int, List[Int]]

  def parseWiring(lines: List[String]): Wiring =
    val wires = lines.flatMap { case s"$light-$others" =>
      others.split(",").map(light.toInt -> _.toInt)
    }
    (wires ++ wires.map(_.swap)).distinct.groupMap(_._1)(_._2)

  // Grid coordinates from the distances to two neighboring corners at (0,0) and (side,0)
  def layout(wiring: Wiring): Map[Int, Point] =
    val corners    = wiring.keys.filter(wiring(_).size == 2)
    val origin     = corners.head
    val fromOrigin = bfs.traverse(origin)(wiring)
    val next       = corners.filter(_ != origin).minBy(fromOrigin)
    val fromNext   = bfs.traverse(next)(wiring)
    val side       = fromOrigin(next)
    wiring.keys.map { light =>
      val x = (fromOrigin(light) - fromNext(light) + side) / 2
      light -> Point(x, fromOrigin(light) - x)
    }.toMap

  val wiring: Wiring = parseWiring(Input("day06.txt").asList)

  val orientations: List[Point => Point] =
    for
      flip <- List[Point => Point](identity, p => Point(-p.x, p.y))
      deg  <- List(0, 90, 180, 270)
    yield p => flip(p).rotate(deg)

  def centerLight(wiring: Wiring): Int =
    val grid = layout(wiring)
    val side = grid.values.map(_.x).max
    grid.collectFirst { case (light, p) if p == Point(side / 2, side / 2) => light }.get

  def partOne(): Int = centerLight(wiring)

  // Orient the grid around light 1 so that lights 1, 2 and 3 land on their anchors
  def position(wiring: Wiring, anchors: Map[Int, Point], light: Int): String =
    val grid = layout(wiring)
    val place = orientations
      .map(orient => (light: Int) => anchors(1) + orient(grid(light) - grid(1)))
      .find(place => anchors.forall((light, p) => place(light) == p))
      .get
    place(light).mkString

  def partTwo(): String =
    position(wiring, Map(1 -> Point(47, 30), 2 -> Point(29, 59), 3 -> Point(56, 35)), 2026)
