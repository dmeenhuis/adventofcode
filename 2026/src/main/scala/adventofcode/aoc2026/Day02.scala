package adventofcode
package aoc2026

import utilities.AdventOfCode.*

object Day02 extends AdventOfCode(Prod):
  private val program: Vector[Char] =
    input.linesIterator.toVector.head.toVector

  private val pattern = "roygbv"
  private val waypoints = pattern.repeat(program.length).toVector

  private val (totalDistance, _) = program.foldLeft[(Int, Option[Char])]((0, Some(waypoints(0)))):
    case ((distance, previousChar), char) =>
      val travelled = previousChar match
        case Some(previousChar) if previousChar == char => 6
        case _ => waypoints.drop(distance).indexOf(char)

      (distance + travelled, Some(char))

  private val (maxDistance, _) = program.foldLeft[(Int, Vector[Char])]((0, program)):
    case ((totalDistance, remainingCharacters), possibleChar) =>
      def calculateDistanceFor(char: Char) = char match
        case c if c == waypoints(totalDistance) => 6
        case _ => waypoints.drop(totalDistance).indexOf(char)

      val (char, distance) = remainingCharacters.toSet.map(c => (c, calculateDistanceFor(c))).maxBy((_, distance) => distance)

      (totalDistance + distance, remainingCharacters.diff(Vector(char)))


  override lazy val pt1: Int = totalDistance
  override lazy val pt2: Int = maxDistance

