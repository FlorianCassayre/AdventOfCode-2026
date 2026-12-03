package adventofcode.solutions

import adventofcode.Definitions.*

@main def Day02 = Day(2) { (input, part) =>

  val colors = "roygbv"
  lazy val colorsStream: LazyList[Char] = colors.to(LazyList) #::: colorsStream

  val program = input.trim

  def compute(program: Seq[Char]): Int =
    val (result, _) = program.foldLeft((0, colorsStream)) { case ((distance, stream), c) =>
      val tail = stream.tail
      val add = tail.takeWhile(_ != c).size + 1
      (distance + add, tail.dropWhile(_ != c))
    }
    result

  part(1) = compute(program)

  val order = (colors.head +: colors.reverse.init).zipWithIndex.toMap

  part(2) = compute(program.sortBy(v => order(v)))

}
