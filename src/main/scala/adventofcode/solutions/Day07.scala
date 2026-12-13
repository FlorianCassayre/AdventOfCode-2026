package adventofcode.solutions

import adventofcode.Definitions.*
import optimus.optimization.model.MPConstraint

import scala.collection.SortedSet

@main def Day07 = Day(7) { (input, part) =>

  case class Vec(x: Int, y: Int):
    override def toString: String = s"$x,$y"

  enum Instruction:
    case At(position: Vec)
    case Offset(vector: Vec, location: String)
    case Between(location1: String, location2: String)
  import Instruction.*

  extension (instruction: Instruction)
    def dependencies: Set[String] = instruction match
      case At(_) => Set.empty
      case Offset(_, location) => Set(location)
      case Between(location1, location2) => Set(location1, location2)

  val instructions = input.toLines.map {
    case s"$a is $where" =>
      val instruction = where match
        case s"at $x,$y" => At(Vec(x.toInt, y.toInt))
        case s"$x,$y from $b" => Offset(Vec(x.toInt, y.toInt), b)
        case s"between $b and $c" => Between(b, c)
      a -> instruction
  }

  import optimus.optimization._
  import optimus.optimization.enums.SolverLib
  import optimus.optimization.model.MPFloatVar
  import optimus.algebra.Int2Const

  def optimizeILP: Map[String, Vec] =
    given MPModel(SolverLib.oJSolver)
    val rawVariableNames = instructions.flatMap((key, value) => value.dependencies + key)
    val variablesMap = rawVariableNames.map(_ -> (MPFloatVar(), MPFloatVar())).toMap
    val elements = Seq(
      [T] => (t: (T, T)) => t._1,
      [T] => (t: (T, T)) => t._2,
    )
    def toConstraint(variables: Map[String, MPFloatVar], lhsVariableName: String, instruction: Instruction, literal: Vec => Int): MPConstraint =
      val lhs = variables(lhsVariableName)
      instruction match
        case At(position) => add(lhs := literal(position))
        case Offset(vector, location) => add(lhs := literal(vector) + variables(location))
        case Between(location1, location2) => add(2 * lhs := variables(location1) + variables(location2))
    val constraints = elements.flatMap { element =>
      val actualVariablesMap = variablesMap.view.mapValues(element.apply).toMap
      instructions.map((name, instruction) =>
        toConstraint(actualVariablesMap, name, instruction, vec => element(Tuple.fromProductTyped(vec)))
      )
    }
    start()
    def resolve(variable: MPFloatVar): Int = variable.value.get.round.toInt
    val result = variablesMap.map { case (name, (vx, vy)) => name -> Vec(resolve(vx), resolve(vy)) }.toMap
    release()
    result

  val result = optimizeILP

  part(1) = result("SHOVEL")

  part(2) = result("X")

}
