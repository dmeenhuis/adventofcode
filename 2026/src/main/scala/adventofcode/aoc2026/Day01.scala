package adventofcode
package aoc2026

import utilities.AdventOfCode.*

object Day01 extends AdventOfCode(Prod):
  private val ids: Vector[Int] =
    input
      .linesIterator
      .toVector
      .map(_.toInt)

  override lazy val pt1: Int =
    ids
      .groupMapReduce(identity)(_ => 1)(_ + _)
      .toVector
      .sortBy((_, count) => -count)
      .take(3)
      .map((id, _) => id)
      .product

  override lazy val pt2: Int =
    ids
      .groupMapReduce(identity)(_ => 1)(_ + _)
      .toVector
      .sortBy((_, count) => count)
      .take(3)
      .map((id, _) => id)
      .product

