package adventofcode.solutions

import adventofcode.Definitions.*

import scala.collection.View

@main def Day01 = Day(1) { (input, part) =>

  val ids = input.toLines.map(_.toInt).groupBy(identity).view.mapValues(_.size).toSeq.sortBy((_, count) => count).map((id, _) => id).view

  def top3(ids: View[Int]) = ids.take(3).product

  part(1) = top3(ids.reverse)

  part(2) = top3(ids)

}
