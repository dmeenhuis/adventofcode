package adventofcode
package aoc2026

import utilities.AdventOfCode.*

object Day02 extends AdventOfCode(Prod):
  private val program: Vector[Char] = input.linesIterator.toVector.head.toVector
  private val pattern = "roygbv"
  private val waypoints = pattern.repeat(program.length).toVector

  private def calculateDistanceFor(char: Char, currentDistance: Int) = char match
    case c if c == waypoints(currentDistance) => 6
    case _ => waypoints.drop(currentDistance).indexOf(char)

  private val totalDistance = program.foldLeft[Int](0):
    case (distance, char) => distance + calculateDistanceFor(char, distance)

  private val (maxDistance, _) = program.foldLeft[(Int, Vector[Char])]((0, program)):
    case ((totalDistance, remainingCharacters), possibleChar) =>
      val (char, distance) = remainingCharacters.toSet.map(c => (c, calculateDistanceFor(c, totalDistance))).maxBy((_, distance) => distance)

      (totalDistance + distance, remainingCharacters.diff(Vector(char)))

  override lazy val pt1: Int = totalDistance
  override lazy val pt2: Int = maxDistance

