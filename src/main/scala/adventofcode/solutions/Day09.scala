package adventofcode.solutions

import adventofcode.Definitions.*

@main def Day09 = Day(9) { (input, part) =>

  case class Vec(i: Int, j: Int):
    infix def +(that: Vec): Vec = Vec(i + that.i, j + that.j)
    def unary_- : Vec = Vec(-i, -j)

  val Top = Vec(-1, 0)
  val Bottom = Vec(1, 0)
  val Left = Vec(0, -1)
  val Right = Vec(0, 1)

  val directions = Set(Top, Bottom, Left, Right)

  enum Trace(val direction1: Vec, val direction2: Vec):
    case TopBottom extends Trace(Top, Bottom)
    case LeftRight extends Trace(Left, Right)
    case BottomRight extends Trace(Bottom, Right)
    case BottomLeft extends Trace(Bottom, Left)
    case TopRight extends Trace(Top, Right)
    case TopLeft extends Trace(Top, Left)
  import Trace.*

  extension (trace: Trace)
    def directionSet = Set(trace.direction1, trace.direction2)

  extension (trace: Trace)
    def baseTime: Int = trace match
      case TopBottom => 2
      case LeftRight => 3
      case BottomRight => 5
      case BottomLeft => 7
      case TopRight => 11
      case TopLeft => 13

  enum Tile:
    case Obstruction
    case TraceUnknown
    case TraceKnown(trace: Trace)
  import Tile.*

  val grid = input.toLines.map(_.map {
    case '#' => Obstruction
    case '.' => TraceUnknown
    case '|' => TraceKnown(TopBottom)
    case '-' => TraceKnown(LeftRight)
    case 'F' => TraceKnown(BottomRight)
    case '7' => TraceKnown(BottomLeft)
    case 'L' => TraceKnown(TopRight)
    case 'J' => TraceKnown(TopLeft)
  })

  val (rows, columns) = (grid.size, grid.head.size)

  def at(grid: IndexedSeq[IndexedSeq[Tile]], position: Vec)(offset: Vec): Option[Tile] =
    val nextPosition = position + offset
    if grid.indices.contains(nextPosition.i) && grid(nextPosition.i).indices.contains(nextPosition.j) then
      Some(grid(nextPosition.i)(nextPosition.j))
    else
      None

  def possible(at: (vec: Vec) => Option[Tile])(trace: Trace): Boolean =
    val directionSet = trace.directionSet
    directions.forall { direction =>
      at(direction) match
        case None | Some(Obstruction) => !directionSet.contains(direction)
        case Some(TraceUnknown) => true
        case Some(TraceKnown(otherTrace)) => directionSet.contains(direction) == otherTrace.directionSet.contains(-direction)
    }

  def partiallySolve(grid: IndexedSeq[IndexedSeq[Tile]]): IndexedSeq[IndexedSeq[Tile]] =
    val newValues =
      for
        i <- grid.indices
        j <- grid(i).indices
        if grid(i)(j) match
          case TraceUnknown => true
          case _ => false
        position = Vec(i, j)
        atGrid = at(grid, position)
        possibleAt = possible(atGrid)
        trace <- Trace.values.toSeq.filter(possibleAt) match
          case Seq(trace) => Some(trace)
          case _ => None
      yield
        position -> trace
    if newValues.nonEmpty then
      partiallySolve(newValues.foldLeft(grid) { case (grid, (position, trace)) => grid.updated(position.i, grid(position.i).updated(position.j, TraceKnown(trace))) })
    else
      grid

  val partiallySolved = partiallySolve(grid)

  def time(grid: IndexedSeq[IndexedSeq[Tile]]): Long = (
      for
        i <- grid.indices
        j <- grid(i).indices
        baseTime = grid(i)(j) match
          case TraceKnown(trace) => trace.baseTime
          case _ => 0
        positionFactor = (i + 1) + j * 1000
      yield baseTime.toLong * positionFactor
    ).sum

  part(1) = time(partiallySolved)

  def solve(grid: IndexedSeq[IndexedSeq[Tile]], position: Vec, trace: Trace, seen: Set[Vec], remaining: Int): Option[IndexedSeq[IndexedSeq[Tile]]] =
    val nextSeen = seen + position
    if seen.contains(position) then
      if remaining == 0 then Some(grid) else None
    else
      trace.directionSet.view.flatMap { direction =>
        val nextPosition = position + direction
        grid(nextPosition.i)(nextPosition.j) match
          case Obstruction => None
          case TraceUnknown =>
            val atGrid = at(grid, nextPosition)
            val possibleAt = possible(atGrid)
            Trace.values.toSeq.filter(possibleAt)
              .flatMap { trace =>
                val updatedGrid = grid.updated(nextPosition.i, grid(nextPosition.i).updated(nextPosition.j, TraceKnown(trace)))
                solve(updatedGrid, nextPosition, trace, nextSeen, remaining - 1)
              }
          case TraceKnown(otherTrace) => solve(grid, nextPosition, otherTrace, nextSeen, remaining)
      }.headOption

  val (initialPosition, initialTile) = (
      for
        i <- partiallySolved.indices
        j <- partiallySolved(i).indices
        tile <- partiallySolved(i)(j) match
          case TraceKnown(trace) => Some(trace)
          case _ => None
      yield (Vec(i, j), tile)
    ).head

  val initialRemaining = partiallySolved.flatten.count {
    case TraceUnknown => true
    case _ => false
  }

  lazy val solved = solve(partiallySolved, initialPosition, initialTile, Set.empty, initialRemaining).get

  part(2) = ??? // time(solved)

}
