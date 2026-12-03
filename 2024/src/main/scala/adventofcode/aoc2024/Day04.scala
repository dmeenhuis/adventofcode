package adventofcode
package aoc2024

import utilities.AdventOfCode.*

object Day04 extends AdventOfCode(Prod):
  val grid: Vector[Vector[Char]] =
    input.linesIterator.map(_.toVector).toVector

  val allCoordinatesFromInput: IndexedSeq[(Int, Int)] =
    for
      y <- grid.indices
      x <- grid(y).indices
    yield (x, y)

  def safeIndexAt(x: Int, y: Int): Option[Char] =
    if x < 0 || y < 0 || x >= grid(0).size || y >= grid.size then None
    else Some(grid(y)(x))

  override lazy val pt1: Int =
    val word = "XMAS"

    def getXmasCountsForCoordinate(x: Int, y: Int) =
      val right = grid(y).slice(x, x + word.size)
      val left  = grid(y).splitAt(x + 1)._1.reverse.slice(0, word.size)
      val down  = grid.slice(y, y + word.size).map(line => line(x))
      val up    =
        grid.splitAt(y + 1)._1.reverse.slice(0, word.size).map(line => line(x))
      val topLeft = Vector(
        safeIndexAt(x, y),
        safeIndexAt(x - 1, y - 1),
        safeIndexAt(x - 2, y - 2),
        safeIndexAt(x - 3, y - 3)
      ).flatten
      val topRight = Vector(
        safeIndexAt(x, y),
        safeIndexAt(x + 1, y - 1),
        safeIndexAt(x + 2, y - 2),
        safeIndexAt(x + 3, y - 3)
      ).flatten
      val bottomLeft = Vector(
        safeIndexAt(x, y),
        safeIndexAt(x - 1, y + 1),
        safeIndexAt(x - 2, y + 2),
        safeIndexAt(x - 3, y + 3)
      ).flatten
      val bottomRight = Vector(
        safeIndexAt(x, y),
        safeIndexAt(x + 1, y + 1),
        safeIndexAt(x + 2, y + 2),
        safeIndexAt(x + 3, y + 3)
      ).flatten

      Vector(right, left, down, up, topLeft, topRight, bottomLeft, bottomRight)
        .count(_.mkString == word)

    allCoordinatesFromInput.map(getXmasCountsForCoordinate).sum

  override lazy val pt2: Int =
    def getSurroundingCoords(x: Int, y: Int) =
      for
        i <- -1 to 1
        j <- -1 to 1
      yield (x + i, y + j)

    def hasXedMas(x: Int, y: Int) =
      val coordsToCheck = getSurroundingCoords(x, y).toVector
      val charOptions   = coordsToCheck.map(safeIndexAt)
      val leg1          =
        Vector(charOptions(0), charOptions(4), charOptions(8)).flatten.mkString
      val leg2 =
        Vector(charOptions(2), charOptions(4), charOptions(6)).flatten.mkString

      List(leg1, leg2).forall(List("MAS", "SAM").contains)

    allCoordinatesFromInput.count(hasXedMas)
