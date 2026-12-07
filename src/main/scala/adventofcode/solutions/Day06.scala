package adventofcode.solutions

import adventofcode.Definitions.*

@main def Day06 = Day(6) { (input, part) =>

  val graph = input.toLines.map {
    case s"$a-$rest" => a.toInt -> rest.split(",").map(_.toInt)
  }
  val undirected = graph.flatMap { case (a, rest) => rest.map(a -> _) }.flatMap(pair => Seq(pair, pair.swap))
  val undirectedMap = undirected.groupBy((a, _) => a).view.mapValues(_.map((_, b) => b).toSet).toMap

  def findEdges(corner: Int): Seq[Int] =
    def findSides(side: Int, previousSide: Int, sides: Seq[Int]): Seq[Int] =
      val neighbours = undirectedMap(side)
      val validNeighbours = neighbours.filter(_ != previousSide).filter(neighbour => undirectedMap(neighbour).sizeIs <= 3)
      val selectedNeighbour = validNeighbours.head
      val nextSides = selectedNeighbour +: sides
      if undirectedMap(selectedNeighbour).sizeIs == 2 then
        nextSides
      else
        findSides(selectedNeighbour, side, nextSides)
    val neighbour = undirectedMap(corner).head
    findSides(neighbour, corner, Seq(neighbour, corner))

  def findRows(rows: IndexedSeq[IndexedSeq[Int]]): IndexedSeq[IndexedSeq[Int]] =
    val row = rows.head
    val rowSet = rows.take(2).flatten.toSet
    val nextRow = row.flatMap(v => undirectedMap(v).diff(rowSet).headOption)
    if nextRow.nonEmpty then findRows(nextRow +: rows) else rows

  val grid =
    val corner = undirectedMap.filter((_, bs) => bs.sizeIs == 2).keys.head
    val edges = findEdges(corner).toIndexedSeq
    findRows(IndexedSeq(edges))

  val (rows, columns) = (grid.size, grid.head.size)

  part(1) = grid(rows / 2)(columns / 2)

  def rotate(grid: IndexedSeq[IndexedSeq[Int]], i: Int): IndexedSeq[IndexedSeq[Int]] =
    if i > 0 then
      rotate(grid.reverse.transpose, i - 1)
    else
      grid

  val transpositions = (0 until 4).map(i => rotate(grid, i)).flatMap(grid => Seq(grid, grid.reverse))

  val targets = Seq((47, 30), (29, 59), (56, 35))
  val targetIndices = targets.indices.map(_ + 1)

  val targetLight = 2026

  def findTransposition(grid: IndexedSeq[IndexedSeq[Int]]): Option[(Int, Int)] =
    val byLight = (
        for
          (row, i) <- grid.zipWithIndex
          (light, j) <- row.zipWithIndex
        yield
          light -> (i, j)
      ).toMap
    targets.zip(targetIndices.map(byLight)) match
      case ((ti, tj), (ri, rj)) +: rest =>
        val (di, dj) = (ti - ri, tj - rj)
        if rest.forall { case ((ti, tj), (ri, rj)) => ri + di == ti && rj + dj == tj } then
          val (li, lj) = byLight(targetLight)
          Some((li + di, lj + dj))
        else
          None

  val (fi, fj) = transpositions.flatMap(findTransposition).head

  part(2) = s"$fi,$fj"

}
