_My solutions to the 2026 edition of [Advent of Code](https://adventofcode.com/2026)._

## Previous participations

* [2025](https://github.com/FlorianCassayre/AdventOfCode-2025)
* [2024](https://github.com/FlorianCassayre/AdventOfCode-2024)
* [2023](https://github.com/FlorianCassayre/AdventOfCode-2023)
* [2022](https://github.com/FlorianCassayre/AdventOfCode-2022)
* [2021](https://github.com/FlorianCassayre/AdventOfCode-2021)
* [2020](https://github.com/FlorianCassayre/AdventOfCode-2020)
* [2019](https://github.com/FlorianCassayre/AdventOfCode-2019)
* [2018](https://github.com/FlorianCassayre/AdventOfCode-2018)
* [2017](https://github.com/FlorianCassayre/AdventOfCode-2017)

## Problem statements & solutions

<div align="center">

| Day | Code |
|:---:|:---:|
| **[01](https://adventofcode.com/2026/day/1)** | [solution](src/main/scala/adventofcode/solutions/Day01.scala) |
| **[02](https://adventofcode.com/2026/day/2)** | [solution](src/main/scala/adventofcode/solutions/Day02.scala) |
| **[03](https://adventofcode.com/2026/day/3)** | [solution](src/main/scala/adventofcode/solutions/Day03.scala) |
| **[04](https://adventofcode.com/2026/day/4)** | [solution](src/main/scala/adventofcode/solutions/Day04.scala) |
| **[05](https://adventofcode.com/2026/day/5)** | [solution](src/main/scala/adventofcode/solutions/Day05.scala) |
| **[06](https://adventofcode.com/2026/day/6)** | [solution](src/main/scala/adventofcode/solutions/Day06.scala) |
| **[07](https://adventofcode.com/2026/day/7)** | [partial solution](src/main/scala/adventofcode/solutions/Day07.scala) |
| **[08](https://adventofcode.com/2026/day/8)** | [solution](src/main/scala/adventofcode/solutions/Day08.scala) |
| **[09](https://adventofcode.com/2026/day/9)** | [partial solution](src/main/scala/adventofcode/solutions/Day09.scala) |
| **[10](https://adventofcode.com/2026/day/10)** | [solution](src/main/scala/adventofcode/solutions/Day10.scala) |
| **[11](https://adventofcode.com/2026/day/11)** | [solution](src/main/scala/adventofcode/solutions/Day11.scala) |
| **[12](https://adventofcode.com/2026/day/12)** | [](src/main/scala/adventofcode/solutions/Day12.scala) |

</div>

In order to make the challenge more interesting, I set myself the following rules:

* **Pure**: no usage of `var` or mutable datastructures
* **Self-contained**: no third-party libraries, one file per day (*)
* **Efficient**: optimal asymptotic complexity, as far as reasonable
* **Concise**: readability is key

Note that these rules do not necessarily apply while _solving_ a problem, but rather when _committing_ the code to this repository.

Furthermore, I strictly prohibit the use of LLM tools when working on these problems.

(*): this rule could be subject to modification, for instance if the puzzles implicitly require it ([Intcode](https://adventofcode.com/2019/day/9) in 2019).

## Usage

This project runs on [Scala](https://scala-lang.org) `3.10.1` and sbt `2.1.2`.

Use the following template to write a solution for a given day:

```Scala
package adventofcode.solutions

import adventofcode.Definitions.*

@main def Day01 = Day(1) { (input, part) =>

  part(1) = ???

  part(2) = ???

}
```
(change `1` to the current day number and fill in the `???`)

Paste your input as a file named `01.txt` in `input/`.

To run the code, enter `sbt run Day01`.

The output(s) will be printed to the console and stored in `output/` as `01-1.txt` and `01-2.txt`.

Additionally, the command `sbt test` will run all the implemented solutions and compare their result against the currently stored output, to detect any potential regression.

## License

MIT
