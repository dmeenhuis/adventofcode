package adventofcode
package aoc2024

import utilities.AdventOfCode.*

object Day13 extends AdventOfCode(Prod):
  case class Button(tokens: Int, x: Int, y: Int)
  case class Prize(x: Int, y: Int)

  case class Game(buttonA: Button, buttonB: Button, prize: Prize):
    def win(): Option[Int] =
      val range =
        for
          a <- 1 until 100
          b <- 1 until 100
        yield (a, b)

      range
        .flatMap: (timesA, timesB) =>
          val amountX = timesA * buttonA.x + timesB * buttonB.x
          val amountY = timesA * buttonA.y + timesB * buttonB.y
          if amountX == prize.x && amountY == prize.y then Some((timesA, timesB))
          else None
        .minOption
        .map((a, b) => buttonA.tokens * a + buttonB.tokens * b)

  val (buttons: Vector[Button], prizes: Vector[Prize]) =
    input
      .linesIterator
      .foldLeft((Vector[Button](), Vector[Prize]())):
        case ((accButtons, accPrizes), line) =>
          line match
            case s"Button A: X$x, Y$y" =>
              (accButtons :+ Button(3, x.toInt, y.toInt), accPrizes)
            case s"Button B: X$x, Y$y" =>
              (accButtons :+ Button(1, x.toInt, y.toInt), accPrizes)
            case s"Prize: X=$x, Y=$y" =>
              (accButtons, accPrizes :+ Prize(x.toInt, y.toInt))
            case _ => (accButtons, accPrizes)

  val games: Vector[Game] =
    buttons
      .grouped(2)
      .zip(prizes)
      .collect { case (Vector(a, b), prize) => Game(a, b, prize) }
      .toVector

  override lazy val pt1: Int =
    games.flatMap(_.win()).sum
