package adventofcode2024.day13
import scala.io.Source
import scala.collection.mutable

object Main extends App:
  case class Button(tokens: Int, x: Int, y: Int)
  case class Prize(x: Int, y: Int) 
  case class Game(buttonA: Button, buttonB: Button, prize: Prize) {
    def win(): Option[Int] = {
      val range = for { a <- 1 until 100;  b <- 1 until 100 } yield (a, b)

      range.map { case (timesA, timesB) => {
        val amountX = timesA * buttonA.x + timesB * buttonB.x
        val amountY = timesA * buttonA.y + timesB * buttonB.y
        if (amountX == prize.x && amountY == prize.y) Some((timesA, timesB)) else None
      } }.flatten.minOption.map { case (a, b) => buttonA.tokens * a + buttonB.tokens * b }
    }
  }

  val (buttons, prizes) = Source.fromFile("day13.txt").getLines.toVector
    .zipWithIndex
    .foldLeft((Vector[Button](), Vector[Prize]())) { case ((accButtons, accPrizes), (line, index)) => {
      line match {
        case s"Button A: X$x, Y$y" => (accButtons :+ Button(3, x.toInt, y.toInt), accPrizes)
        case s"Button B: X$x, Y$y" => (accButtons :+ Button(1, x.toInt, y.toInt), accPrizes)
        case s"Prize: X=$x, Y=$y" => (accButtons, accPrizes :+ Prize(x.toInt, y.toInt))
        case _ => (accButtons, accPrizes)
      }
    } }
  
  val games = buttons.grouped(2).zipWithIndex.map { case (Vector(a, b), index) => Game(a, b, prizes(index)) }.toVector
  
  println(s"Part 1: ${games.flatMap(_.win()).sum}")
  println(s"Part 2:")

