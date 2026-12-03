package adventofcode
package aoc2024

import utilities.AdventOfCode.*

object Day10 extends AdventOfCode(Prod):
  case class Pos(x: Int, y: Int, height: Int)

  val grid: Vector[Vector[Int]] =
    input.linesIterator.map(_.map(_.asDigit).toVector).toVector

  val allPositions: IndexedSeq[Pos] =
    for
      y <- grid.indices
      x <- grid(y).indices
    yield Pos(x, y, grid(y)(x))

  val startingPositions: Vector[Pos] =
    allPositions.filter(_.height == 0).toVector

  def isWithinBounds(pos: Pos): Boolean =
    pos.x >= 0 && pos.y >= 0 && pos.x < grid(0).size && pos.y < grid.size

  def getSurroundingPositions(pos: Pos): Vector[Pos] =
    Vector(
      (pos.x - 1, pos.y),
      (pos.x + 1, pos.y),
      (pos.x, pos.y - 1),
      (pos.x, pos.y + 1)
    )
      .flatMap((x, y) => allPositions.find(p => p.x == x && p.y == y))
      .filter(isWithinBounds)

  def findTrailHeadSummits(trailheads: Vector[Pos]): Map[Pos, Vector[Pos]] =
    def loop(
      start: Pos,
      current: Pos,
      summits: Map[Pos, Vector[Pos]]
    ): Map[Pos, Vector[Pos]] =
      val positionsOneUp =
        getSurroundingPositions(current).filter(_.height == current.height + 1)

      if positionsOneUp.isEmpty then summits
      else
        positionsOneUp.foldLeft(summits)((acc, p) =>
          if p.height == 9 then
            acc + (start -> acc.get(start).fold(Vector())(n => n :+ p))
          else loop(start, p, acc)
        )

    trailheads.foldLeft(trailheads.map(_ -> Vector[Pos]()).toMap)((acc, pos) =>
      loop(pos, pos, acc)
    )

  override lazy val pt1: Int =
    findTrailHeadSummits(startingPositions).values.map(_.distinct.size).sum

  override lazy val pt2: Int =
    findTrailHeadSummits(startingPositions).values.map(_.size).sum
