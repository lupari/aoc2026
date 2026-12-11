import aoclib.Graphs.{aStar, bfs}
import aoclib.GridExtensions.*
import aoclib.Input
import aoclib.Points.Point

object Day10:

  type Region = Grid[Char]
  def parse(text: String): List[Region] = text.split("\n\n").toList.map(_.toGrid)

  val regions: List[Region] = parse(Input("day10.txt").asString)

  case class Robot(start: Point, shelter: Point, shelterDistance: Map[Point, Int]):
    def canEnter(p: Point): Boolean = shelterDistance.contains(p)

  def robots(region: Region): List[Robot] =
    def open(p: Point): Boolean = region.get(p).exists(_ != '#')
    region.toList.collect { case (shelter, 'S') =>
      val shelterDistance = bfs.traverse(shelter)(_.neighbors.filter(open))
      val start           = shelterDistance.keys.find(region(_) == '@').get
      Robot(start, shelter, shelterDistance)
    }

  // Simply walk to shelter
  def individually(region: Region): Long =
    robots(region).map(r => r.shelterDistance(r.start).toLong).sum

  // Search over the positions of all robots at once. No robot can get to shelter faster than
  // its own shortest path, which makes the farthest robot's distance an admissible heuristic.
  def broadcast(region: Region): Long =
    val group = robots(region)
    def move(positions: List[Point], d: Point) =
      positions.zip(group).map((p, r) => if r.canEnter(p + d) then p + d else p)
    def farthest(positions: List[Point]) =
      positions.zip(group).map((p, r) => r.shelterDistance(p)).max
    aStar(group.map(_.start), group.map(_.shelter))(ps =>
      Point.neighbors.map(d => move(ps, d) -> 1).toSet
    )(farthest).get

  def productOfIndividually(regions: List[Region]): Long = regions.map(individually).product
  def productOfBroadcast(regions: List[Region]): Long    = regions.map(broadcast).product

  def partOne(): Long = productOfIndividually(regions)
  def partTwo(): Long = productOfBroadcast(regions)
