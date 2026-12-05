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

  def squares(rotated: Boolean): Int = (
      for
        t1 <- trees
        t2 <- trees
        if t1.i < t2.i && t1.j <= t2.j
        d = Vec(t1.j - t2.j, t2.i - t1.i)
        if rotated || d.i * d.j == 0
        if treeSet.contains(t2 + d) && treeSet.contains(t1 + d)
      yield 1
    ).sum

  part(1) = squares(rotated = false)

  part(2) = squares(rotated = true)

}
