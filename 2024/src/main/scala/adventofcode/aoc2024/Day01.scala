package adventofcode
package aoc2024

import utilities.AdventOfCode.*

object Day01 extends AdventOfCode(Prod):
  val pairs: Vector[(Int, Int)] =
    input
      .linesIterator
      .toVector
      .map:
        case s"$a   $b" => (a.toInt, b.toInt)

  val left: Vector[Int]  = pairs.map(_._1)
  val right: Vector[Int] = pairs.map(_._2)

  override lazy val pt1: Int =
    left
      .sorted
      .zip(right.sorted)
      .map((a, b) => (a - b).abs)
      .sum

  override lazy val pt2: Int =
    val grouped = right.groupBy(identity).view.mapValues(_.size).toMap

    left
      .map: a =>
        val rightValue = if grouped.contains(a) then grouped(a) else 0
        a * rightValue
      .sum
