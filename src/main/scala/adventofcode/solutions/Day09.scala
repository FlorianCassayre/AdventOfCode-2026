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

  val totalTiles = grid.flatten.count(_ != Obstruction)

  def hasCycle(grid: IndexedSeq[IndexedSeq[Tile]], starts: Set[Vec], totalTiles: Int): Boolean =
    def loop(start: Vec, previous: Vec, current: Vec, steps: Int): Boolean =
      if current == start then steps < totalTiles
      else
        grid(current.i)(current.j) match
          case TraceKnown(trace) =>
            val next = if current + trace.direction1 == previous then current + trace.direction2 else current + trace.direction1
            loop(start, current, next, steps + 1)
          case _ => false
    starts.exists(start =>
      grid(start.i)(start.j) match
        case TraceKnown(startTrace) => loop(start, start, start + startTrace.direction1, 1)
        case _ => false
    )

  def partiallySolve(grid: IndexedSeq[IndexedSeq[Tile]], updates: Set[Vec]): Option[IndexedSeq[IndexedSeq[Tile]]] =
    val resolvedUpdates = updates.flatMap(position => directions.map(position + _)).filter(p => grid.indices.contains(p.i) && grid(p.i).indices.contains(p.j))
    val newValues =
      for
        Vec(i, j) <- resolvedUpdates
        if grid(i)(j) match
          case TraceUnknown => true
          case _ => false
        position = Vec(i, j)
        atGrid = at(grid, position)
        possibleAt = possible(atGrid)
        trace <- Trace.values.toSeq.filter(possibleAt) match
          case Seq(trace) => Some(Some(trace))
          case Seq() => Some(None)
          case _ => None
      yield
        position -> trace
    val newValuesFlattened = newValues.flatMap((position, trace) => trace.map(position -> _))
    if newValuesFlattened.sizeIs != newValues.size then
      None
    else if newValues.nonEmpty then
      val newGrid = newValuesFlattened.foldLeft(grid) { case (grid, (position, trace)) => grid.updated(position.i, grid(position.i).updated(position.j, TraceKnown(trace))) }
      val newUpdates = newValuesFlattened.map((position, _) => position)
      if hasCycle(newGrid, newUpdates, totalTiles) then None else partiallySolve(newGrid, newUpdates)
    else
      Some(grid)

  val allPositions = (
    for
      i <- grid.indices
      j <- grid(i).indices
    yield Vec(i, j)).toSet

  val partiallySolved = partiallySolve(grid, allPositions).get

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

  val (initialPosition, initialTile) = (
    for
      i <- partiallySolved.indices
      j <- partiallySolved(i).indices
      tile <- partiallySolved(i)(j) match
        case TraceKnown(trace) => Some(trace)
        case _ => None
    yield (Vec(i, j), tile)).head

  def branchOrder(grid: IndexedSeq[IndexedSeq[Tile]], position: Vec, trace: Trace, fromDirection: Vec): Int =
    val toDirection = if trace.direction1 == -fromDirection then trace.direction2 else trace.direction1
    val nextPosition = position + toDirection
    if grid.indices.contains(nextPosition.i) && grid(nextPosition.i).indices.contains(nextPosition.j) then
      grid(nextPosition.i)(nextPosition.j) match
        case TraceKnown(_) => 0
        case TraceUnknown => Trace.values.count(possible(at(grid, nextPosition)))
        case Obstruction => totalTiles
    else
      totalTiles

  def touchesBoundary(grid: IndexedSeq[IndexedSeq[Tile]], position: Vec, from: Vec, seen: Set[Vec]): Boolean =
    directions.map(position + _)
      .exists(n => n != from && !(grid.indices.contains(n.i) && grid(n.i).indices.contains(n.j) && grid(n.i)(n.j) != Obstruction && !seen.contains(n)))

  def allUnseenReachable(grid: IndexedSeq[IndexedSeq[Tile]], head: Vec, nextSeen: Set[Vec]): Boolean =
    val blocked = nextSeen - initialPosition
    def bfs(border: Set[Vec], visited: Set[Vec]): Int =
      if border.isEmpty then
        visited.size
      else
        val nextBorder =
          for
            current <- border
            allowedDirections = grid(current.i)(current.j) match
              case TraceKnown(trace) => trace.directionSet
              case _ => directions
            direction <- allowedDirections
            next = current + direction
            if grid.indices.contains(next.i) && grid(next.i).indices.contains(next.j)
            if !blocked.contains(next) && !visited.contains(next)
            if grid(next.i)(next.j) match
              case Obstruction => false
              case TraceUnknown => true
              case TraceKnown(trace) => trace.directionSet.contains(-direction)
          yield next
        bfs(nextBorder, visited ++ nextBorder)
    bfs(Set(initialPosition), Set(initialPosition)) == (totalTiles - blocked.size)

  def solve(grid: IndexedSeq[IndexedSeq[Tile]], position: Vec, trace: Trace, seen: Set[Vec]): Option[IndexedSeq[IndexedSeq[Tile]]] =
    val nextSeen = seen + position
    if seen.contains(position) then
      if position == initialPosition && seen.size == totalTiles then Some(grid) else None
    else
      trace.directionSet.view.flatMap { direction =>
        val nextPosition = position + direction
        grid(nextPosition.i)(nextPosition.j) match
          case Obstruction => None
          case TraceUnknown =>
            val atGrid = at(grid, nextPosition)
            val possibleAt = possible(atGrid)
            Trace.values
              .filter(possibleAt)
              .sortBy(t => branchOrder(grid, nextPosition, t, direction))
              .view
              .flatMap { trace =>
                val updatedGrid = grid.updated(nextPosition.i, grid(nextPosition.i).updated(nextPosition.j, TraceKnown(trace)))
                partiallySolve(updatedGrid, Set(nextPosition)).flatMap { updatedGridCollapsed =>
                  if !(touchesBoundary(grid, nextPosition, position, seen) || (updatedGridCollapsed != updatedGrid)) || allUnseenReachable(updatedGridCollapsed, nextPosition, nextSeen) then
                    solve(updatedGridCollapsed, nextPosition, trace, nextSeen)
                  else
                    None
                }
              }
          case TraceKnown(otherTrace) => if otherTrace.directionSet.contains(-direction) then solve(grid, nextPosition, otherTrace, nextSeen) else None
      }.headOption

  val solved = solve(partiallySolved, initialPosition, initialTile, Set.empty).get

  part(2) = time(solved)

}
