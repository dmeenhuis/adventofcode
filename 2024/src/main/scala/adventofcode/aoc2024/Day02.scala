package adventofcode
package aoc2024

import utilities.AdventOfCode.*

object Day02 extends AdventOfCode(Prod):
  case class Report(levels: Vector[Int]):
    private def containsValidLevels(levels: Vector[Int]): Boolean =
      val allAscending  = levels == levels.sorted
      val allDescending = levels == levels.sorted.reverse
      val allDiffsValid =
        levels.sliding(2).forall(pair => (1 to 3).contains((pair(1) - pair(0)).abs))

      (allAscending || allDescending) && allDiffsValid

    private def problemDampener(): Boolean =
      levels
        .indices
        .exists: index =>
          val dampenedLevels = levels.patch(index, Nil, 1)
          containsValidLevels(dampenedLevels)

    def isValid(): Boolean             = containsValidLevels(levels)
    def isValidWithDampener(): Boolean = isValid() || problemDampener()

  val reports: Vector[Report] =
    input
      .linesIterator
      .toVector
      .map(line => Report(line.split(" ").map(_.toInt).toVector))

  override lazy val pt1: Int =
    reports.count(_.isValid())

  override lazy val pt2: Int =
    reports.count(_.isValidWithDampener())
