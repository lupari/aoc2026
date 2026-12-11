import lib.Input

object Day11:

  // Inclusive range of accumulator values
  case class Span(lo: Long, hi: Long):
    def isEmpty: Boolean           = lo > hi
    def contains(x: Long): Boolean = lo <= x && x <= hi
    def atMost(y: Long): Span      = Span(lo, hi min y)
    def atLeast(y: Long): Span     = Span(lo max y, hi)
  object Span:
    val empty: Span = Span(1, 0)
    // Far beyond any value the program can produce, yet safe from Long overflow
    val everything: Span = Span(-4_000_000_000_000_000_000L, 4_000_000_000_000_000_000L)

  enum Op:
    case Add(x: Long)
    case SubtractFrom(x: Long)

    def apply(acc: Long): Long =
      this match
        case Add(x)          => acc + x
        case SubtractFrom(x) => x - acc
    def apply(span: Span): Span = this match
      case Add(x)          => Span(span.lo + x, span.hi + x)
      case SubtractFrom(x) => Span(x - span.hi, x - span.lo)

  enum Condition:
    case Always
    case LessThan(y: Long)
    case GreaterThan(y: Long)

    def holds(acc: Long): Boolean =
      this match
        case Always         => true
        case LessThan(y)    => acc < y
        case GreaterThan(y) => acc > y

    // (values where the condition holds, values where it does not)
    def split(span: Span): (Span, Span) = this match
      case Always         => (span, Span.empty)
      case LessThan(y)    => (span.atMost(y - 1), span.atLeast(y))
      case GreaterThan(y) => (span.atLeast(y + 1), span.atMost(y))

  case class Instruction(op: Op, condition: Condition):
    def apply(acc: Long): Long = if condition.holds(acc) then op(acc) else acc
    def apply(span: Span): List[Span] =
      val (runs, skips) = condition.split(span)
      List(op(runs), skips).filterNot(_.isEmpty)

  val AddPattern      = """acc = acc \+ (-?\d+)(.*)""".r
  val SubtractPattern = """acc = (-?\d+) - acc(.*)""".r
  val LessPattern     = """ if acc < (-?\d+)""".r
  val GreaterPattern  = """ if acc > (-?\d+)""".r

  def parseCondition(s: String): Condition = s match
    case ""                => Condition.Always
    case LessPattern(y)    => Condition.LessThan(y.toLong)
    case GreaterPattern(y) => Condition.GreaterThan(y.toLong)

  def parse(line: String): Instruction = line match
    case AddPattern(x, rest)      => Instruction(Op.Add(x.toLong), parseCondition(rest))
    case SubtractPattern(x, rest) => Instruction(Op.SubtractFrom(x.toLong), parseCondition(rest))

  type Program = List[Instruction]
  val program: Program = Input("day11.txt").asList.map(parse)

  def run(program: Program, input: Long): Long =
    program.foldLeft(input)((acc, instruction) => instruction(acc))

  // Runs every possible input through the program at once, as spans. An instruction splits a span
  // into pieces and maps each piece one-to-one, so every input ends up in exactly one final span.
  def countInputs(program: Program, output: Long): Long =
    val piecesBySpan: Map[Span, Long] =
      program.foldLeft(Map(Span.everything -> 1L)) { (piecesBySpan, instruction) =>
        piecesBySpan.toList
          .flatMap((span, pieces) => instruction(span).map(_ -> pieces))
          .groupMapReduce(_._1)(_._2)(_ + _)
      }
    // Each piece maps one-to-one, so a span containing the output holds exactly one of its inputs
    piecesBySpan.collect { case (span, pieces) if span.contains(output) => pieces }.sum

  def partOne(): Long = run(program, 2026)
  def partTwo(): Long = countInputs(program, 2026)
