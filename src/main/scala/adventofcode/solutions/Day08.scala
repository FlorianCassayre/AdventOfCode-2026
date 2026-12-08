package adventofcode.solutions

import adventofcode.Definitions.*

@main def Day08 = Day(8) { (input, part) =>

  val (seed, passwordStart, passwordLength) = input.toLines match
    case Seq(s"Seed: $seed", s"Password start: $passwordStart", s"Password length: $passwordLength") => (seed, passwordStart.toInt, passwordLength.toInt)

  def solve(password: String, step: Int): String =
    val startIndex = passwordStart - 1
    val endIndex = startIndex + passwordLength
    if password.length >= endIndex then
      password.substring(startIndex, endIndex)
    else
      val nextPassword = password + password.substring(step - 1, 2 * step - 1).reverse
      solve(nextPassword, step + 1)

  part(1) = solve(seed, 1)

  def triangular(v: Long): Long = v * (v + 1) / 2
  def inverseTriangularFloor(v: Long): Long = Math.floor((Math.sqrt(8 * v + 1) - 1) / 2).toLong

  def solveRecursive(i: Long): Char =
    if i < seed.length then
      seed(i.toInt)
    else
      val n = inverseTriangularFloor(i - seed.length) + 1
      val previousLength = seed.length + triangular(n - 1)
      val offset = i - previousLength
      solveRecursive(2 * n - 2 - offset)

  val actualOffset = passwordStart + 100000000000000L - 1

  part(2) = (0 until passwordLength).map(actualOffset + _).map(solveRecursive).mkString

}
