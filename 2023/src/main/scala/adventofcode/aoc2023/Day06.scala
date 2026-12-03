package adventofcode
package aoc2023

import utilities.AdventOfCode.*

// Time:      7  15   30
// Distance:  9  40  200

object Day06 extends AdventOfCode(Prod):
  case class RaceAttempt(speed: Int, distance: Int)

  val (time: Vector[Int], distance: Vector[Int]) =
    input
      .linesIterator
      .foldLeft((Vector[Int](), Vector[Int]())):
        case ((accTime, accDistance), line) =>
          line match
            case s"Time: $timeEntries" =>
              (
                "([\\d]+)".r.findAllMatchIn(timeEntries).map(_.matched.toInt).toVector,
                accDistance
              )
            case s"Distance: $distanceEntries" =>
              (
                accTime,
                "([\\d]+)".r.findAllMatchIn(distanceEntries).map(_.matched.toInt).toVector
              )
            case _ => (accTime, accDistance)

  override lazy val pt1: Int =
    time
      .zip(distance)
      .map: (time, distance) =>
        (0 to time).count(elapsedTime =>
          RaceAttempt(elapsedTime, (time - elapsedTime) * elapsedTime)
            .distance > distance
        )
      .product

  override lazy val pt2: Int =
    val (time2, distance2) = (time.mkString.toLong, distance.mkString.toLong)
    (0L to time2).count(elapsedTime =>
      (time2 - elapsedTime) * elapsedTime > distance2
    )
