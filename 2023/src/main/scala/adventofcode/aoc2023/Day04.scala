package adventofcode
package aoc2023

import utilities.AdventOfCode.*

object Day04 extends AdventOfCode(Prod):
  case class CardGame(
    number: Int,
    cardNumbers: Vector[Int],
    winningNumbers: Vector[Int]
  ):
    val matching: Int = winningNumbers.intersect(cardNumbers).length
    val points: Int   =
      if matching == 0 then 0 else Math.pow(2, matching - 1).toInt

  def parseNumbers(input: String): Vector[Int] =
    input.split(' ').filter(!_.isBlank).map(_.toInt).toVector

  val cards: List[CardGame] =
    input
      .linesIterator
      .map:
        case s"Card $cardNum: $winningNumbers | $cardNumbers" =>
          CardGame(
            cardNum.trim.toInt,
            parseNumbers(cardNumbers),
            parseNumbers(winningNumbers)
          )
      .toList

  override lazy val pt1: Int =
    cards.map(_.points).sum

  override lazy val pt2: Long =
    val initialCopies = Vector.fill(cards.length)(1L)
    val copies        =
      cards
        .zipWithIndex
        .foldLeft(initialCopies):
          case (acc, (card, index)) =>
            (1 to card.matching).foldLeft(acc)((innerAcc, i) =>
              innerAcc.updated(index + i, innerAcc(index + i) + innerAcc(index))
            )

    copies.sum
