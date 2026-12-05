package adventofcode.solutions

import adventofcode.Definitions.*

@main def Day04 = Day(4) { (input, part) =>

  val barcodes: Seq[Seq[Option[Char]]] = input.toLines.map(_.map {
    case '?' => None
    case c => Some(c)
  })

  def possible(barcode: Seq[Option[Char]], length: Int): Boolean =
    barcode.grouped(length).map(g => g ++ IndexedSeq.fill(length - g.size)(None)).toIndexedSeq
      .transpose.forall(_.flatten.toSet.sizeIs <= 1)

  def solve(barcode: Seq[Option[Char]]): Int =
    barcode.indices.map(_ + 1).find(possible(barcode, _)).head

  part(1) = barcodes.map(solve).sum

  part(2) = solve(barcodes.flatten)

}
