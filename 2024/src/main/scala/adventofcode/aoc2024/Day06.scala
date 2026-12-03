package adventofcode
package aoc2024

import utilities.AdventOfCode.*

object Day06 extends AdventOfCode(Prod):
  case class Pos(x: Int, y: Int):
    def +(that: Pos): Pos =
      Pos(x + that.x, y + that.y)

  val directions: Map[Pos, Pos] =
    Map(
      Pos(0, -1) -> Pos(1, 0),
      Pos(1, 0)  -> Pos(0, 1),
      Pos(0, 1)  -> Pos(-1, 0),
      Pos(-1, 0) -> Pos(0, -1)
    )

  case class PuzzleMap(input: Vector[Vector[Char]]):
    def findInitialGuardPosition(): Pos =
      input
        .flatten
        .find(_ == '^')
        .map: char =>
          val y = input.indexWhere(_.contains(char))
          val x = input(y).indexOf(char)
          Pos(x, y)
        .get

    def optionalCharAt(x: Int, y: Int): Option[Char] =
      if x < 0 || y < 0 || x >= input(0).size || y >= input.size then None
      else Some(input(y)(x))

    def walk(startPosition: Pos, initialDirection: Pos): Set[Pos] =
      def loop(pos: Pos, dir: Pos, visited: Set[(Pos, Pos)]): Set[Pos] =
        if visited.contains(pos -> dir) then Set()
        else
          val nextPos = pos + dir

          optionalCharAt(nextPos.x, nextPos.y) match
            case Some('#') => loop(pos, directions(dir), visited)
            case Some(_)   => loop(nextPos, dir, visited + (pos -> dir))
            case _         => visited.map((p, _) => p) + pos

      loop(startPosition, initialDirection, Set())

  val grid: Vector[Vector[Char]] =
    input.linesIterator.map(_.toVector).toVector

  val map: PuzzleMap        = PuzzleMap(grid)
  val guardPosition: Pos    = map.findInitialGuardPosition()
  val initialDirection: Pos = Pos(0, -1)

  override lazy val pt1: Int =
    map.walk(guardPosition, initialDirection).size

  override lazy val pt2: Int =
    map
      .walk(guardPosition, initialDirection)
      .toVector
      .map:
        case Pos(x, y) =>
          PuzzleMap(grid.updated(y, grid(y).updated(x, '#')))
            .walk(guardPosition, initialDirection)
            .size
      .count(_ == 0)
