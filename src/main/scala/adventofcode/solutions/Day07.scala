package adventofcode.solutions

import adventofcode.Definitions.*

import scala.collection.SortedSet

@main def Day07 = Day(7) { (input, part) =>

  case class Vec(x: Int, y: Int):
    infix def +(that: Vec): Vec = Vec(x + that.x, y + that.y)
    infix def -(that: Vec): Vec = Vec(x - that.x, y - that.y)
    def mid(that: Vec): Vec = Vec((x + that.x) / 2, (y + that.y) / 2)
    def symmetry(that: Vec): Vec = that + (that - this)
    override def toString: String = s"$x,$y"

  val Zero = Vec(0, 0)

  enum Instruction:
    case At(position: Vec)
    case Offset(vector: Vec, location: String)
    case Between(location1: String, location2: String)
    case Symmetry(location1: String, location2: String)
  import Instruction.*

  given Ordering[Instruction] = Ordering.by(_ => 0)

  extension (instruction: Instruction)
    def dependencies: Set[String] = instruction match
      case At(_) => Set.empty
      case Offset(_, location) => Set(location)
      case Between(location1, location2) => Set(location1, location2)
      case Symmetry(location1, location2) => Set(location1, location2)

  extension (instruction: Instruction)
    def evaluated(values: Map[String, Vec]): Vec = instruction match
      case At(position) => position
      case Offset(vector, location) => values(location) + vector
      case Between(location1, location2) => values(location1).mid(values(location2))
      case Symmetry(location1, location2) => values(location1).symmetry(values(location2))

  extension (instruction: Instruction)
    def variants(variable: String): Set[(String, Instruction)] = instruction match
      case at: At => Set.empty
      case Offset(vector, location) => Set((location, Offset(Zero - vector, variable)))
      case Between(location1, location2) => Set((location1, Symmetry(variable, location2)), (location2, Symmetry(location1, variable)))
      case Symmetry(location1, location2) => Set((location1, Between(variable, location2)), (location2, Between(location1, variable)))

  val Shovel = "SHOVEL"

  val originalInstructions = input.toLines.map {
    case s"$a is $where" =>
      val instruction = where match
        case s"at $x,$y" => At(Vec(x.toInt, y.toInt))
        case s"$x,$y from $b" => Offset(Vec(x.toInt, y.toInt), b)
        case s"between $b and $c" => Between(b, c)
      a -> instruction
  }.toMap

  val instructions = originalInstructions.toSet.flatMap((variable, instruction) => instruction.variants(variable) + (variable -> instruction))
  val instructionsMap = instructions.groupBy((variable, _) => variable).view.mapValues(_.map((_, instruction) => instruction).toSet)

  val initialSortedSet = SortedSet.from(instructions.map((variable, instruction) => (instruction.dependencies.nonEmpty, variable, instruction)))

  val dependentMap = instructions.flatMap((variable, instruction) => instruction.dependencies.map(_ -> variable)).groupBy((variable, _) => variable).view.mapValues(_.map((_, dependent) => dependent).toSet).toMap

  def solve(remaining: SortedSet[(Boolean, String, Instruction)], values: Map[String, Vec]): Map[String, Vec] = remaining.headOption match
    case Some(key @ (b, variable, instruction)) =>
      val tail = remaining - key
      if values.contains(variable) || b then
        solve(tail, values)
      else
        val value = instruction.evaluated(values)
        val nextValues = values + (variable -> value)
        val toUpdate = dependentMap.getOrElse(variable, Set.empty)
        val updatedRemaining = toUpdate.flatMap(dependency => instructionsMap.getOrElse(dependency, Set.empty).map(dependency -> _))
          .map((variable, instruction) => (!instruction.dependencies.forall(nextValues.contains), variable, instruction))
        val nextRemaining = tail -- updatedRemaining.map((b, v, i) => (!b, v, i)) ++ updatedRemaining
        solve(nextRemaining, nextValues)
    case None => values

  val solved = solve(initialSortedSet, Map.empty)

  part(1) = solved(Shovel)

  part(2) = ??? // solved("X")

}
