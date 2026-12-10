package assignments

import lib.Graphs.{aStar, bfs}
import lib.GridExtensions.*
import lib.Input
import lib.Points.Point

object Day10:

  val regions: List[Grid[Char]] =
    Input("day10.txt").asString.trim.split("\n\n").toList.map(_.toGrid)

  case class Robot(start: Point, shelter: Point, shelterDistance: Map[Point, Int]):
    def canEnter(p: Point): Boolean = shelterDistance.contains(p)

  def robots(region: Grid[Char]): List[Robot] =
    def open(p: Point): Boolean = region.get(p).exists(_ != '#')
    region.toList.collect { case (shelter, 'S') =>
      val shelterDistance = bfs.traverse(shelter)(_.neighbors.filter(open))
      val start           = shelterDistance.keys.find(region(_) == '@').get
      Robot(start, shelter, shelterDistance)
    }

  // Simply walk to shelter
  def individually(region: Grid[Char]): Long =
    robots(region).map(r => r.shelterDistance(r.start).toLong).sum

  // Search over the positions of all robots at once. No robot can get to shelter faster than
  // its own shortest path, which makes the farthest robot's distance an admissible heuristic.
  def broadcast(region: Grid[Char]): Long =
    val group = robots(region)
    def move(positions: List[Point], d: Point): List[Point] =
      positions.zip(group).map((p, r) => if r.canEnter(p + d) then p + d else p)
    def farthest(positions: List[Point]): Long =
      positions.zip(group).map((p, r) => r.shelterDistance(p)).max
    aStar(group.map(_.start), group.map(_.shelter))(ps =>
      Point.neighbors.map(d => move(ps, d) -> 1).toSet
    )(farthest).get

  def partOne(): Long = regions.map(individually).product
  def partTwo(): Long = regions.map(broadcast).product
