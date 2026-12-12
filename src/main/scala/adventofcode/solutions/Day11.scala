package adventofcode.solutions

import adventofcode.Definitions.*

@main def Day11 = Day(11) { (input, part) =>

  enum Operation:
    case Add(constant: Long)
    case Subtract(constant: Long)

    def apply(acc: Long): Long = this match
      case Add(constant) => acc + constant
      case Subtract(constant) => constant - acc
    def inverse(acc: Long): Long = this match
      case Add(constant) => acc - constant
      case Subtract(constant) => constant - acc

  import Operation.*

  enum Condition:
    case Less(constant: Long)
    case Greater(constant: Long)

    def apply(acc: Long): Boolean = this match
      case Less(constant) => acc < constant
      case Greater(constant) => acc > constant

  import Condition.*

  case class Instruction(operation: Operation, condition: Option[Condition]):
    def apply(acc: Long): Long = if condition.forall(_(acc)) then operation(acc) else acc

  val program = input.toLines.map {
    case s"acc = $rhs" =>
      val (operationRaw, condition) = rhs match
        case s"$operation if acc $op $constant" =>
          val constantValue = constant.toLong
          val condition = op match
            case "<" => Less(constantValue)
            case ">" => Greater(constantValue)
          (operation, Some(condition))
        case operation => (operation, None)
      val operation = operationRaw match
        case s"acc + $constant" => Add(constant.toLong)
        case s"$constant - acc" => Subtract(constant.toLong)
      Instruction(operation, condition)
  }

  def evaluate(n: Long): Long = program.foldLeft(n)((acc, instruction) => instruction(acc))

  val Target = 2026

  part(1) = evaluate(Target)

  case class Interval(min: Long, max: Long):
    def intersect(that: Interval): Interval = Interval(min.max(that.min), max.min(that.max))
    def isEmpty: Boolean = min > max
    def size: Long = if isEmpty then 0 else (max - min) + 1

  def merge(intervals: Set[Interval]): Set[Interval] =
    def mergeInternal(result: Seq[Interval], remaining: Seq[Interval]): Set[Interval] = remaining match
      case head +: tail =>
        val nextResult = result match
          case resultHead +: resultTail =>
            val nextHead =
              if head.min > resultHead.max + 1 then
                Seq(head, resultHead)
              else
                Seq(Interval(resultHead.min, resultHead.max.max(head.max)))
            nextHead ++ resultTail
          case _ => head +: result
        mergeInternal(nextResult, tail)
      case _ => result.toSet
    mergeInternal(Seq.empty, intervals.toSeq.filter(!_.isEmpty).sortBy(_.min))

  val (minValue, maxValue) = (Long.MinValue + 1, Long.MaxValue - 1)

  extension (condition: Condition)
    def toInterval: Interval = condition match
      case Less(constant) => Interval(minValue, constant - 1)
      case Greater(constant) => Interval(constant + 1, maxValue)

  val result = program.foldRight(Set(Interval(Target, Target))) { (instruction: Instruction, states: Set[Interval]) =>
    val operation = instruction.operation
    states.flatMap { state =>
      val previousInterval =
        val a = operation.inverse(state.min)
        val b = operation.inverse(state.max)
        Interval(a.min(b), a.max(b))
      val nextStates = instruction.condition match
        case Some(condition) =>
          val interval = condition.toInterval
          Set(
            previousInterval.intersect(interval),
            state.intersect(Interval(minValue, interval.min - 1)),
            state.intersect(Interval(interval.max + 1, maxValue))
          )
        case None => Set(previousInterval)
      merge(nextStates)
    }
  }

  part(2) = result.toSeq.map(_.size).sum

}
