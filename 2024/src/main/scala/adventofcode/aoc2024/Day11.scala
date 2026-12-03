package adventofcode
package aoc2024

import scala.collection.mutable

import utilities.AdventOfCode.*

object Day11 extends AdventOfCode(Prod):
  val stones: Vector[Int] =
    input.linesIterator.mkString.split(' ').map(_.toInt).toVector

  val cache: mutable.Map[(Long, Int), Long] =
    mutable.Map.empty[(Long, Int), Long]

  def blink(number: Int, times: Int): Long =
    def loop(stone: Long, remaining: Int): Long =
      (stone, remaining) match
        case (_, 0)                                  => 1
        case (0, t)                                  => loop(1, t - 1)
        case (s, t) if s.toString.length % 2 == 0 =>
          val (l, r) = s.toString.splitAt(s.toString.length / 2)
          cache.getOrElseUpdate((l.toInt, t), loop(l.toInt, t - 1)) +
            cache.getOrElseUpdate((r.toInt, t), loop(r.toInt, t - 1))
        case (s, t) => loop(s * 2024, t - 1)

    loop(number, times)

  override lazy val pt1: Long =
    stones.map(blink(_, 25)).sum

  override lazy val pt2: Long =
    stones.map(blink(_, 75)).sum
