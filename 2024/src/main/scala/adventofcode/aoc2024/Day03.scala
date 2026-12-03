package adventofcode
package aoc2024

import utilities.AdventOfCode.*

object Day03 extends AdventOfCode(Prod):
  val program: String = input.linesIterator.mkString

  override lazy val pt1: Int =
    val pattern = "mul\\(([\\d]+),([\\d]+)\\)".r
    pattern
      .findAllMatchIn(program)
      .map(m => m.group(1).toInt * m.group(2).toInt)
      .sum

  override lazy val pt2: Int =
    val pattern = "do\\(\\)|don't\\(\\)|mul\\(([\\d]+),([\\d]+)\\)".r
    pattern
      .findAllMatchIn(program)
      .foldLeft((0, true)):
        case ((sum, enabled), m) =>
          m.group(0) match
            case "do()"    => (sum, true)
            case "don't()" => (sum, false)
            case _         =>
              if enabled then (sum + m.group(1).toInt * m.group(2).toInt, enabled)
              else (sum, enabled)
      ._1
