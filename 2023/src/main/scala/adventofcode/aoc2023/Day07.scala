package adventofcode
package aoc2023

import utilities.AdventOfCode.*

object Day07 extends AdventOfCode(Prod):
  val cardValues: Map[Char, Int] =
    Vector('A', 'K', 'Q', 'J', 'T', '9', '8', '7', '6', '5', '4', '3', '2')
      .reverse
      .zipWithIndex
      .toMap

  val cardValues2: Map[Char, Int] =
    Vector('A', 'K', 'Q', 'T', '9', '8', '7', '6', '5', '4', '3', '2', 'J')
      .reverse
      .zipWithIndex
      .toMap

  case class CardHand(cards: Vector[Char], bid: Int) extends Ordered[CardHand]:
    def getType(): Int =
      val sameCardCounts =
        cards.groupBy(identity).toVector.map(_._2.length).sorted.reverse
      val mostCardsCount =
        if sameCardCounts.length >= 1 then sameCardCounts(0) else 0
      val secondMostCardsCount =
        if sameCardCounts.length > 1 then sameCardCounts(1) else 0

      if mostCardsCount == 5 then 7                                    // five of a kind
      else if mostCardsCount == 4 then 6                               // four of a kind
      else if mostCardsCount == 3 && secondMostCardsCount == 2 then 5  // full house
      else if mostCardsCount == 3 then 4                               // three of a kind
      else if mostCardsCount == 2 && secondMostCardsCount == 2 then 3  // two pair
      else if mostCardsCount == 2 then 2                               // one pair
      else 1

    def compare(that: CardHand): Int =
      def byCardValues() =
        cards
          .zip(that.cards)
          .foldLeft(0):
            case (sortValue, (cardA, cardB)) =>
              if sortValue == 0 then cardValues(cardA).compareTo(cardValues(cardB))
              else sortValue

      val compared = getType().compareTo(that.getType())

      if compared == 0 then byCardValues() else compared

  case class CardHandWithJokers(cards: Vector[Char], bid: Int)
      extends Ordered[CardHandWithJokers]:
    def getType(): Int =
      val sameCardCounts =
        cards
          .filter(_ != 'J')
          .groupBy(identity)
          .toVector
          .map(_._2.length)
          .sorted
          .reverse
      val jokersCount    = cards.count(_ == 'J')
      val mostCardsCount =
        if sameCardCounts.length >= 1 then sameCardCounts(0) else 0
      val secondMostCardsCount =
        if sameCardCounts.length > 1 then sameCardCounts(1) else 0

      if mostCardsCount == 5 || mostCardsCount + jokersCount == 5 then 7 // five of a kind
      else if mostCardsCount == 4 || mostCardsCount + jokersCount == 4 then 6 // four of a kind
      else if (mostCardsCount == 3 || mostCardsCount + jokersCount == 3) && secondMostCardsCount == 2
      then 5 // full house
      else if mostCardsCount == 3 || mostCardsCount + jokersCount == 3 then 4 // three of a kind
      else if mostCardsCount == 2 && secondMostCardsCount == 2 then 3         // two pair
      else if mostCardsCount == 2 || mostCardsCount + jokersCount == 2 then 2 // one pair
      else 1

    def compare(that: CardHandWithJokers): Int =
      def byCardValues() =
        cards
          .zip(that.cards)
          .foldLeft(0):
            case (sortValue, (cardA, cardB)) =>
              if sortValue == 0 then
                cardValues2(cardA).compareTo(cardValues2(cardB))
              else sortValue

      val compared = getType().compareTo(that.getType())

      if compared == 0 then byCardValues() else compared

  val lines: Vector[String] = input.linesIterator.toVector

  override lazy val pt1: Int =
    val games = lines.foldLeft(Vector[CardHand]()): (acc, line) =>
      val parts = line.split(' ').toVector
      acc :+ CardHand(parts(0).toVector, parts(1).toInt)

    games
      .sorted
      .zip(LazyList.from(1))
      .map((hand, rank) => hand.bid * rank)
      .sum

  override lazy val pt2: Int =
    val games2 = lines.foldLeft(Vector[CardHandWithJokers]()): (acc, line) =>
      val parts = line.split(' ').toVector
      acc :+ CardHandWithJokers(parts(0).toVector, parts(1).toInt)

    games2
      .sorted
      .zip(LazyList.from(1))
      .map((hand, rank) => hand.bid * rank)
      .sum
