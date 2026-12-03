package adventofcode
package aoc2024

import utilities.AdventOfCode.*

object Day08 extends AdventOfCode(Prod):
  case class Pos(x: Int, y: Int):
    def +(that: Pos): Pos = Pos(x + that.x, y + that.y)
    def -(that: Pos): Pos = Pos(x - that.x, y - that.y)

  case class Antenna(frequency: Char, position: Pos)

  val grid: Vector[Vector[Char]] =
    input.linesIterator.map(_.toVector).toVector

  val allCoords: IndexedSeq[Pos] =
    for
      y <- grid.indices
      x <- grid(y).indices
    yield Pos(x, y)

  def isWithinBounds(pos: Pos): Boolean =
    pos.x >= 0 && pos.y >= 0 && pos.x < grid(0).size && pos.y < grid.size

  val antennas: IndexedSeq[Antenna] =
    allCoords
      .filter { case Pos(x, y) => grid(y)(x) != '.' }
      .map { case Pos(x, y) => Antenna(grid(y)(x), Pos(x, y)) }

  def calculateAntinodes(
    depth: Int,
    withResonantHarmonics: Boolean = false
  ): Set[Pos] =
    antennas
      .groupBy(_.frequency)
      .values
      .foldLeft(Set[Pos]()):
        case (antinodes, antennas) =>
          antinodes ++ antennas
            .combinations(2)
            .foldLeft(antinodes):
              case (innerAntinodes, IndexedSeq(a, b)) =>
                def subtract(p: Pos, d: Pos, count: Int = 0): Set[Pos] =
                  if count < depth then Set(p - d) ++ subtract(p - d, d, count + 1)
                  else Set()
                def add(p: Pos, d: Pos, count: Int = 0): Set[Pos] =
                  if count < depth then Set(p + d) ++ add(p + d, d, count + 1)
                  else Set()

                val diff          = a.position - b.position
                val antinodes     = subtract(b.position, diff) ++ add(a.position, diff)
                val antennaCoords =
                  if withResonantHarmonics then antennas.map(_.position).toSet
                  else Set()

                innerAntinodes ++ antinodes ++ antennaCoords
              case (innerAntinodes, _) => innerAntinodes
      .filter(isWithinBounds)

  override lazy val pt1: Int =
    calculateAntinodes(1).size

  override lazy val pt2: Int =
    calculateAntinodes(grid(0).size, withResonantHarmonics = true).size
