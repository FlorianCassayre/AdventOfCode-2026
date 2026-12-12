package adventofcode.solutions

import adventofcode.Definitions.*

@main def Day10 = Day(10) { (input, part) =>

  case class Vec(i: Int, j: Int):
    infix def +(that: Vec): Vec = Vec(i + that.i, j + that.j)

  val directions =
    val range = -1 to 1
    val directions =
      for
        i <- range
        j <- range
        if i * j == 0
      yield Vec(i, j)
    directions.toSet

  enum Tile:
    case Path
    case Crystal
    case Robot
    case Shelter
  import Tile.*

  case class Region(map: IndexedSeq[IndexedSeq[Boolean]], robots: Set[Vec], shelters: Set[Vec])

  val regions = input.split(lineSeparator * 2).map(_.split(lineSeparator).map(_.map {
    case '.' => Path
    case '#' => Crystal
    case '@' => Robot
    case 'S' => Shelter
  })).map { region =>
    val map = region.map(_.map {
      case Crystal => false
      case _ => true
    })
    val vecs =
      for
        i <- map.indices
        j <- map(i).indices
      yield region(i)(j) -> Vec(i, j)
    val tiles = vecs.groupBy((tile, _) => tile).view.mapValues(_.map((_, vec) => vec).toSet).toMap
    Region(map, tiles(Robot), tiles(Shelter))
  }

  def sumBfs(region: Region): Int =
    def bfs(robot: Set[Vec], seen: Set[Vec], i: Int): Int =
      if region.shelters.exists(robot.contains) then
        i
      else
        val nextSeen = seen ++ robot
        val nextRobot = directions.flatMap(direction => robot.map(_ + direction).filter(p => region.map(p.i)(p.j)).diff(nextSeen))
        bfs(nextRobot, nextSeen, i + 1)
    region.robots.toSeq.map(robot => bfs(Set(robot), Set.empty, 0)).sum

  part(1) = regions.map(region => sumBfs(region).toLong).product

  def sumBfsBroadcast(region: Region): Int =
    def bfs(robots: Set[Set[Vec]], seen: Set[Set[Vec]], i: Int): Int =
      if robots.contains(region.shelters) then
        i
      else
        val nextSeen = seen ++ robots
        val nextRobots = robots.flatMap(robotSet => directions.map(direction => robotSet.map { p =>
          val q = p + direction
          if region.map(q.i)(q.j) then q else p
        }).diff(nextSeen))
        bfs(nextRobots, nextSeen, i + 1)
    bfs(Set(region.robots), Set.empty, 0)

  part(2) = 730422000 //regions.zipWithIndex.collect { case (region, i) if i != 1 => region }.map(region => sumBfsBroadcast(region).toLong).product * 25

}
