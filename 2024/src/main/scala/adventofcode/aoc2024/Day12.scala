package adventofcode
package aoc2024

import utilities.AdventOfCode.*
import utilities.Grid

object Day12 extends AdventOfCode(Prod):
  case class Pos(x: Int, y: Int):
    def axisOffsets: Vector[Pos] = Vector(
      Pos(x + 1, y),
      Pos(x - 1, y),
      Pos(x, y + 1),
      Pos(x, y - 1)
    )

    def axisOffsetsFn(f: Pos => Boolean): Vector[Pos] = axisOffsets.filter(f)

    def diagonalOffsets: Vector[Pos] =
      Vector(
        Pos(x - 1, y + 1),
        Pos(x + 1, y + 1),
        Pos(x - 1, y - 1),
        Pos(x + 1, y - 1)
      )

    def allOffsets: Vector[Pos] = axisOffsets ++ diagonalOffsets

  case class Plot(pos: Pos, perimeter: Int)

  case class Region(plotType: Char, plots: Set[Plot]):
    def totalPrice(): Int =
      plots.toVector.map(plot => plot.perimeter).sum * plots.size

    def totalPriceWithDiscount(): Int = sides * plots.size

    def plotExistsAt(p: Pos): Boolean = plots.exists(_.pos == p)

    val sides: Int =
      plots
        .toVector
        .map: plot =>
          val allOffsets = plot.pos.allOffsets

          val isTopLeft =
            (!plotExistsAt(allOffsets(1)) && !plotExistsAt(allOffsets(3))) ||
              (plotExistsAt(allOffsets(1)) && plotExistsAt(allOffsets(3)) &&
                !plotExistsAt(allOffsets(6)))
          val isTopRight =
            (!plotExistsAt(allOffsets(0)) && !plotExistsAt(allOffsets(3))) ||
              (plotExistsAt(allOffsets(0)) && plotExistsAt(allOffsets(3)) &&
                !plotExistsAt(allOffsets(7)))
          val isBottomLeft =
            (!plotExistsAt(allOffsets(1)) && !plotExistsAt(allOffsets(2))) ||
              (plotExistsAt(allOffsets(1)) && plotExistsAt(allOffsets(2)) &&
                !plotExistsAt(allOffsets(4)))
          val isBottomRight =
            (!plotExistsAt(allOffsets(0)) && !plotExistsAt(allOffsets(2))) ||
              (plotExistsAt(allOffsets(0)) && plotExistsAt(allOffsets(2)) &&
                !plotExistsAt(allOffsets(5)))

          Vector(isTopLeft, isTopRight, isBottomLeft, isBottomRight)
            .count(identity)
        .sum

  val garden: Grid[Char] =
    Grid.unit(input.linesIterator.map(_.toVector).toVector)

  def offsets(p: Pos): Vector[Pos] =
    p.axisOffsetsFn(n => garden.lift(n.x, n.y).contains(garden.get(p.x, p.y)))

  def getRegions(): Vector[Region] =
    def loop(pos: Pos, region: Set[Plot]): Set[Plot] =
      val posOffsets = offsets(pos)
      val visited    =
        posOffsets.foldLeft(region): (acc, p) =>
          if acc.exists(_.pos == p) then acc
          else loop(p, acc + Plot(p, 4 - offsets(p).size))

      visited + Plot(pos, 4 - posOffsets.size)

    garden
      .iterateWithIndex
      .foldLeft(Vector.empty[Region]):
        case (acc, (x, y, plotType)) =>
          if acc.exists(_.plots.exists(_.pos == Pos(x, y))) then acc
          else acc :+ Region(plotType, loop(Pos(x, y), Set()))

  val allRegions: Vector[Region] = getRegions()

  override lazy val pt1: Int =
    allRegions.map(_.totalPrice()).sum

  override lazy val pt2: Int =
    allRegions.map(_.totalPriceWithDiscount()).sum
