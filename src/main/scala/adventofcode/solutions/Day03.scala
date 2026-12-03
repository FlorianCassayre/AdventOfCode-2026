package adventofcode.solutions

import adventofcode.Definitions.*

@main def Day03 = Day(3) { (input, part) =>

  case class Vec(i: Int, j: Int):
    infix def +(that: Vec): Vec = Vec(i + that.i, j + that.j)

  val map = input.toLines.map(_.map {
    case '#' => true
    case '.' => false
  })

  val trees =
    for
      (row, i) <- map.zipWithIndex
      (v, j) <- row.zipWithIndex
      if v
    yield Vec(i, j)

  val treeSet = trees.toSet

  val squares = (
      for
        t1 <- trees
        t2 <- trees
        if t1.i < t2.i && t1.j < t2.j
        if t2.i - t1.i == t2.j - t1.j
        if treeSet.contains(t1.copy(i = t2.i)) && treeSet.contains(t1.copy(j = t2.j))
      yield 1
    ).sum

  part(1) = squares

  val squaresRotated = (
    for
      t1 <- trees
      t2 <- trees
      if t1.i < t2.i && t1.j > t2.j
      di = t2.i - t1.i
      dj = t2.j - t1.j
      t3 = t2 + Vec(-dj, di)
      t4 = t1 + Vec(-dj, di)
      if treeSet.contains(t3) && treeSet.contains(t4)
    yield 1
  ).sum

  part(2) = squares + squaresRotated

}
