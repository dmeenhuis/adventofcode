package adventofcode
package aoc2024

import utilities.AdventOfCode.*

object Day05 extends AdventOfCode(Prod):
  case class Rule(first: Int, last: Int)

  case class Update(pageNumbers: Vector[Int]):
    def getMiddlePageNumber(): Int = pageNumbers(pageNumbers.size / 2)

    def applyRules(rules: Vector[Rule]): Vector[Int] =
      def process(input: Vector[Int]) =
        rules.foldLeft(input):
          case (pageNums, Rule(first, last)) =>
            val firstIndex = pageNums.indexOf(first)
            val lastIndex  = pageNums.indexOf(last)

            (firstIndex, lastIndex) match
              case (-1, _)         => pageNums
              case (_, -1)         => pageNums
              case (f, l) if f > l => pageNums.updated(f, last).updated(l, first)
              case _               => pageNums

      var previous = pageNumbers
      var current  = process(pageNumbers)

      while current != previous do
        previous = current
        current = process(current)

      current

  case class Rules(rules: Vector[Rule]):
    def isUpdateValid(update: Update): Boolean =
      rules.forall:
        case Rule(first, last) =>
          val firstIndex = update.pageNumbers.indexOf(first)
          val lastIndex  = update.pageNumbers.indexOf(last)

          firstIndex == -1 || lastIndex == -1 || firstIndex < lastIndex

    def invalidUpdates(updates: Vector[Update]): Vector[Update] =
      updates.filter(update => !isUpdateValid(update))

    def validUpdates(updates: Vector[Update]): Vector[Update] =
      updates.filter(isUpdateValid)

  val (ruleLines: Vector[Rule], updates: Vector[Update]) =
    input
      .linesIterator
      .foldLeft((Vector[Rule](), Vector[Update]())):
        case ((accRules, accUpdates), line) =>
          line match
            case s"$first|$last" =>
              (accRules :+ Rule(first.toInt, last.toInt), accUpdates)
            case "" => (accRules, accUpdates)
            case updates =>
              (
                accRules,
                accUpdates :+ Update(updates.split(",").map(_.toInt).toVector)
              )

  val rules: Rules = Rules(ruleLines)

  override lazy val pt1: Int =
    rules.validUpdates(updates).map(_.getMiddlePageNumber()).sum

  override lazy val pt2: Int =
    rules
      .invalidUpdates(updates)
      .map(update => Update(pageNumbers = update.applyRules(rules.rules)))
      .map(_.getMiddlePageNumber())
      .sum
