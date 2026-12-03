package adventofcode
package aoc2024

import utilities.AdventOfCode.*

object Day07 extends AdventOfCode(Prod):
  case class Calibration(
    testValue: Long,
    numbers: Vector[Long],
    operators: Vector[String]
  ):
    def isValid(): Boolean =
      // Generate all possible combinations of operators
      val operatorCombinations =
        val operatorCount = numbers.length - 1
        (1 to operatorCount).foldLeft(Vector(Vector.empty[String])): (acc, _) =>
          for
            combo <- acc
            op    <- operators
          yield combo :+ op

      // Combine the numbers with each operator combination
      val combinations = operatorCombinations.map: ops =>
        numbers
          .zipAll(ops, 0L, "")
          .flatMap((num, op) => Seq(num.toString, op))

      combinations
        .map: entries =>
          entries
            .zipWithIndex
            .foldLeft(0L):
              case (acc, (char, index)) =>
                char match
                  case "+"               => acc + entries(index + 1).toLong
                  case "*"               => acc * entries(index + 1).toLong
                  case "||"              => s"$acc${entries(index + 1)}".toLong
                  case num if index == 0 => num.toLong
                  case _                 => acc
        .contains(testValue)

  val lines: Vector[String] = input.linesIterator.toVector

  def calibrations(operators: Vector[String]): Vector[Calibration] =
    lines.map:
      case s"$testValue: $numbers" =>
        Calibration(
          testValue.toLong,
          numbers.split(" ").map(_.toLong).toVector,
          operators
        )

  override lazy val pt1: Long =
    calibrations(Vector("+", "*")).filter(_.isValid()).map(_.testValue).sum

  override lazy val pt2: Long =
    calibrations(Vector("+", "*", "||")).filter(_.isValid()).map(_.testValue).sum
