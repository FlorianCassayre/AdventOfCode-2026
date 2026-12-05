package adventofcode.solutions

import adventofcode.Definitions.*

@main def Day05 = Day(5) { (input, part) =>

  enum Button:
    case Append(value: Int)
    case Multiply(value: Int)
    case Divide(value: Int)
    case Replace(value: Int, replacement: Int)
    case Octal
    case Backspace

  import Button.*

  val buttons = input.trim.split(" ").map {
    case s"[$d]" => d
  }.map {
    case "oct" => Octal
    case "bksp" => Backspace
    case s"*$d" => Multiply(d.toInt)
    case s"/$d" => Divide(d.toInt)
    case s"$d1->$d2" => Replace(d1.toInt, d2.toInt)
    case d => Append(d.toInt)
  }

  val Ten = 10

  def execute(button: Button, value: Int): Int = button match
    case Append(v) => value * Ten + v
    case Multiply(v) => value * v
    case Divide(v) => value / v
    case Replace(v, replacement) => value.toString.replace(v.toString, replacement.toString).toInt
    case Octal => value.toOctalString.toInt
    case Backspace => value / Ten

  def bfs(max: Option[Int]): Int =
    def bfs(values: Set[Int], visited: Set[Int], i: Int): Int =
      val nextVisited = visited ++ values
      val nextValues =
        for
          value <- values
          button <- buttons
          executed = execute(button, value)
          if executed.toString.sizeIs <= 4
          if !nextVisited.contains(executed)
        yield executed
      if nextValues.isEmpty || max.exists(i >= _) then nextVisited.sum else bfs(nextValues, nextVisited, i + 1)
    bfs(Set(0), Set.empty, 0)

  part(1) = bfs(Some(3))

  part(2) = bfs(None)

}
