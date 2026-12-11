import aoclib.Graphs.floodfill
import aoclib.GridExtensions.*
import aoclib.Input
import aoclib.Points.Point
import aoclib.Points.Point.{east, north, south, west}
import scala.annotation.tailrec

object Day09:

  type Edge = Set[Point]

  val shapes: Map[Char, Set[Point]] = Map(
    '|' -> Set(north, south),
    '-' -> Set(east, west),
    'F' -> Set(south, east),
    '7' -> Set(south, west),
    'L' -> Set(north, east),
    'J' -> Set(north, west)
  )
  val shapeOf: Map[Set[Point], Char] = shapes.map(_.swap)

  // A board of traces, solved by deciding which edges between neighboring tiles are connected
  final class Circuit(grid: Grid[Char]):

    // Edges known to be connected (on) or known not to be (off)
    case class Board(on: Set[Edge], off: Set[Edge]):
      def connected(p: Point): Set[Edge] = edgesAt(p).intersect(on)
      def undecided(p: Point): Set[Edge] = edgesAt(p).filterNot(e => on(e) || off(e))
      def linked(p: Point): Set[Point]   = connected(p).flatMap(_ - p)

    val tiles: Set[Point] = grid.collect { case (p, tile) if tile != '#' => p }.toSet
    val edgesAt: Map[Point, Set[Edge]] =
      tiles.map(p => p -> p.neighbors.filter(tiles).map(q => Set(p, q)).toSet).toMap

    // Known traces decide all of their sides
    val start: Board =
      val known =
        grid.toList.collect { case (p, tile) if shapes.contains(tile) => p -> shapes(tile) }
      val on = known.flatMap((p, directions) => directions.map(d => Set(p, p + d))).toSet
      Board(on, known.flatMap((p, _) => edgesAt(p)).toSet -- on)

    // A tile with two connections takes no more; a tile with only two possible connections
    // takes both. Only tiles at the far end of a changed edge need another look.
    @tailrec
    def settle(b: Board, todo: List[Point]): Board =
      todo match
        case p :: rest =>
          val open      = b.undecided(p)
          val connected = b.connected(p).size
          val affected  = open.flatMap(_ - p).toList
          if open.isEmpty then settle(b, rest)
          else if connected == 2 then settle(b.copy(off = b.off ++ open), affected ++ rest)
          else if connected + open.size <= 2 then
            settle(b.copy(on = b.on ++ open), affected ++ rest)
          else settle(b, rest)
        case _ => b

    // The segment of connected traces each tile belongs to, named after one of its tiles
    def segments(b: Board): Map[Point, Point] =
      tiles.foldLeft(Map.empty[Point, Point]) { (segment, p) =>
        if segment.contains(p) then segment
        else segment ++ floodfill(p, b.linked)(_ => true).map(_ -> p)
      }

    // Subtour elimination
    def earlyLoopEdges(b: Board): Set[Edge] =
      val segment = segments(b)
      if segment.values.toSet.size == 1 then Set.empty
      else tiles.flatMap(b.undecided).filter(_.map(segment).size == 1)

    // Settle with the local rules; when they stall, rule out early loops and settle again
    @tailrec
    def repair(b: Board, singleLoop: Boolean, todo: List[Point] = tiles.toList): Board =
      val settled = settle(b, todo)
      val closing = if singleLoop then earlyLoopEdges(settled) else Set.empty
      if closing.isEmpty then settled
      else repair(settled.copy(off = settled.off ++ closing), singleLoop, closing.flatten.toList)

    def printTime(b: Board): Long =
      val baseTime = Map('|' -> 2, '-' -> 3, 'F' -> 5, '7' -> 7, 'L' -> 11, 'J' -> 13)
      tiles.toList // a list, so equal print times aren't dropped
        .filter(b.connected(_).size == 2)
        .map(p => baseTime(shapeOf(b.linked(p).map(_ - p))).toLong * (1 + p.y + 1000 * p.x))
        .sum

    def solve(singleLoop: Boolean): Long = printTime(repair(start, singleLoop))

  def parse(lines: List[String]): Circuit = Circuit(lines.mkString("\n").toGrid)

  val circuit: Circuit = Circuit(Input("day09.txt").asGrid)

  def partOne(): Long = circuit.solve(singleLoop = false)
  def partTwo(): Long = circuit.solve(singleLoop = true)
