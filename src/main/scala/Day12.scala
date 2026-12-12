import aoclib.Graphs.{bfs, dijkstra}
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

  enum Side(val direction: Point):
    case Left extends Side(Point.west)
    case Right extends Side(Point.east)
    case Top extends Side(Point.north)
    case Bottom extends Side(Point.south)

    def opposite: Side =
      this match
        case Left   => Right
        case Right  => Left
        case Top    => Bottom
        case Bottom => Top

    // Position along this side
    def along(p: Point): Long =
      this match
        case Left | Right => p.y
        case Top | Bottom => p.x

    // The cells of this side of a square of the given size, in order
    def cells(size: Int): Seq[Point] = (0 until size).map { i =>
      this match
        case Left   => Point(0, i)
        case Right  => Point(size - 1, i)
        case Top    => Point(i, 0)
        case Bottom => Point(i, size - 1)
    }

  // A doorway on the outer wall of a block, `offset` cells along its side
  case class Port(side: Side, offset: Long)

  // A square of cells seen from the outside: how far apart its doorways are, walking inside it.
  // Only doorways leading to another doorway are kept; any other is a dead end. That keeps a
  // block small however large it is, since few paths run all the way across one.
  case class Block(size: Long, links: Map[Port, Map[Port, Long]])

  // A single room deployed in mundane mode
  def mundane(layout: Grid[Char]): Block =
    val size = math.sqrt(layout.size.toDouble).toInt
    val doors =
      for
        side <- Side.values.toList
        cell <- side.cells(size) if layout(cell) == '.'
      yield cell -> Port(side, side.along(cell))
    val links = doors.map { (cell, port) =>
      val distance = bfs.traverse(cell)(_.neighbors.filter(p => layout.get(p).contains('.')))
      port -> doors.collect {
        case (other, to) if other != cell && distance.contains(other) =>
          to -> distance(other).toLong
      }.toMap
    }
    Block(size, links.toMap.filter(_._2.nonEmpty))

  // A room deployed in recursive mode: its template filled with the given blocks, seen as one
  // block. A walk inside it goes between doorways of the blocks in it, through a block along its
  // links or across one step into the neighboring block.
  def recursive(template: Grid[Char], blocks: Map[Char, Block]): Block =
    case class Doorway(cell: Point, port: Port)
    def blockAt(cell: Point): Option[Block] = template.get(cell).map(blocks)

    def next(d: Doorway): Set[(Doorway, Long)] =
      val through =
        blockAt(d.cell).toSet.flatMap(_.links(d.port)).map((p, w) => Doorway(d.cell, p) -> w)
      val neighbor = d.cell + d.port.side.direction
      val facing   = Port(d.port.side.opposite, d.port.offset)
      val across =
        blockAt(neighbor).filter(_.links.contains(facing)).map(_ => Doorway(neighbor, facing) -> 1L)
      through ++ across

    val inner = blockAt(Point.zero).get.size
    // Doorways on the outer wall, by the port they are on the whole block
    val outer: Map[Doorway, Port] = template.keys.toList.flatMap { cell =>
      blockAt(cell).toList.flatMap(_.links.keys).collect {
        case port if !template.contains(cell + port.side.direction) =>
          Doorway(cell, port) -> port.copy(offset = port.side.along(cell) * inner + port.offset)
      }
    }.toMap
    val links = outer.map { (start, port) =>
      val (distance, _) = dijkstra(start)(next)(_ => false)
      port -> outer.collect {
        case (end, to) if end != start && distance.contains(end) =>
          to -> distance(end)
      }
    }
    Block(inner * math.sqrt(template.size.toDouble).toLong, links.filter(_._2.nonEmpty))

  // Every room as a block after the given number of recursive expansions
  def expanded(schematic: Map[Char, Room], expansions: Int): Map[Char, Block] =
    val mundaneRooms = schematic.view.mapValues(room => mundane(room.layout)).toMap
    (0 to expansions).foldLeft(mundaneRooms) { (blocks, _) =>
      schematic.view.mapValues(room => recursive(room.template, blocks)).toMap
    }

  def fewestSteps(schematic: Map[Char, Room], expansions: Int): Long =
    val workshop = expanded(schematic, expansions)('T')
    val crossings =
      for
        (from, ends) <- workshop.links if from.side == Side.Left
        (to, steps)  <- ends if to.side == Side.Right
      yield steps
    crossings.min

  def partOne(): Long = fewestSteps(schematic, 8)
