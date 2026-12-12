import aoclib.Graphs.dijkstra
import aoclib.GridExtensions.*
import aoclib.Input
import aoclib.Points.Point

object Day12:

  case class Room(template: Grid[Char], layout: Grid[Char])

  def parse(text: String): Map[Char, Room] =
    text
      .split("Room \"")
      .toList
      .map(_.linesIterator.filter(_.nonEmpty).toList)
      .collect { case header :: diagrams =>
        val (template, layout) = diagrams.splitAt(diagrams.size / 2)
        header.head -> Room(template.mkString("\n").toGrid, layout.mkString("\n").toGrid)
      }
      .toMap

  val schematic: Map[Char, Room] = parse(Input("day12.txt").asString)

  // Rooms and blocks of rooms alike have one door in the middle of each side
  enum Side(val direction: Point):
    case North extends Side(Point.north)
    case East extends Side(Point.east)
    case South extends Side(Point.south)
    case West extends Side(Point.west)

    def opposite: Side =
      this match
        case North => South
        case East  => West
        case South => North
        case West  => East

    def door(width: Int): Point = this match
      case North => Point(width / 2, 0)
      case East  => Point(width - 1, width / 2)
      case South => Point(width / 2, width - 1)
      case West  => Point(0, width / 2)

  type Block = Map[(Side, Side), Long]

  def width(grid: Grid[Char]): Int = grid.keys.map(_.x).max + 1

  // Distances are symmetric, so the last door needs no search of its own
  def doorDistances[A](door: Side => A)(next: A => Iterable[(A, Long)]): Block =
    val distances =
      for
        from <- Side.values.toList.init
        (steps, _) = dijkstra(door(from))(next)(_ => false)
        to       <- Side.values.toList if to.ordinal > from.ordinal
        distance <- steps.get(door(to)).toList
        pair     <- List((from, to) -> distance, (to, from) -> distance)
      yield pair
    distances.toMap

  def mundane(layout: Grid[Char]): Block =
    def next(p: Point) = p.neighbors.filter(layout.get(_).contains('.')).map(_ -> 1L)
    doorDistances(_.door(width(layout)))(next)

  def recursive(template: Grid[Char], blocks: Map[Char, Block]): Block =
    case class Door(cell: Point, side: Side)
    def next(d: Door): Iterable[(Door, Long)] =
      val block    = blocks(template(d.cell))
      val through  = Side.values.flatMap(to => block.get(d.side -> to).map(Door(d.cell, to) -> _))
      val neighbor = d.cell + d.side.direction
      val across   = Option.when(template.contains(neighbor))(Door(neighbor, d.side.opposite) -> 1L)
      through ++ across
    doorDistances(side => Door(side.door(width(template)), side))(next)

  def expanded(schematic: Map[Char, Room], expansions: Int): Map[Char, Block] =
    val mundaneRooms = schematic.view.mapValues(room => mundane(room.layout)).toMap
    (1 to expansions).foldLeft(mundaneRooms) { (blocks, _) =>
      schematic.view.mapValues(room => recursive(room.template, blocks)).toMap
    }

  def fewestSteps(schematic: Map[Char, Room], expansions: Int): Long =
    val workshop = recursive(schematic('T').template, expanded(schematic, expansions))
    workshop(Side.West -> Side.East)

  def partOne(): Long = fewestSteps(schematic, 8)
