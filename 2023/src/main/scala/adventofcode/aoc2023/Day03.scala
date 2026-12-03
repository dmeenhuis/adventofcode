package adventofcode
package aoc2023

import utilities.AdventOfCode.*

object Day03 extends AdventOfCode(Prod):
  val lines: IndexedSeq[String] = input.linesIterator.toIndexedSeq
  val numbersPattern            = "([0-9]+)".r
  val gearPattern               = "([\\*]+)".r
  val numRows: Int              = lines.length
  val numCols: Int              = lines.head.length

  val charMatrix: List[List[Char]] =
    List.tabulate(numRows, numCols)((x, y) => lines(x).charAt(y))

  def isSymbol(c: Char): Boolean = !c.isDigit && c != '.'

  def calculateAdjacentCharacterCoordinates(
    start: Int,
    end: Int,
    currentRowIndex: Int
  ): List[(Int, Int)] =
    val colStart = if start == 0 then 0 else start - 1
    val colEnd   = if end == numCols then numCols else end + 1
    val rowStart = if currentRowIndex == 0 then 0 else currentRowIndex - 1
    val rowEnd   =
      if currentRowIndex == numRows - 1 then numRows - 1
      else currentRowIndex + 1

    val colRange = colStart until colEnd
    val rowRange = rowStart to rowEnd

    rowRange.foldLeft(List[(Int, Int)]()): (acc, y) =>
      acc ++ colRange.map(x => (x, y))

  def coordinateContainsSymbol(coordinate: (Int, Int)): Boolean =
    val (x, y) = coordinate
    isSymbol(charMatrix(y)(x))

  def coordinateContainsDigit(coordinate: (Int, Int)): Boolean =
    val (x, y) = coordinate
    charMatrix(y)(x).isDigit

  def getPartNumberOnCoordinate(coordinate: (Int, Int)): Int =
    val (x, y) = coordinate
    val row    = charMatrix(y)

    numbersPattern
      .findAllMatchIn(row.mkString)
      .filter(m => m.start <= x && m.end >= x)
      .toList
      .head
      .matched
      .toInt

  override lazy val pt1: Int =
    charMatrix
      .zipWithIndex
      .foldLeft(List[Int]()):
        case (partNumbers, (lineChars, index)) =>
          val foundPartNumbersInLine =
            numbersPattern
              .findAllMatchIn(lineChars.mkString)
              .map(m =>
                (
                  m.matched.toInt,
                  calculateAdjacentCharacterCoordinates(m.start, m.end, index)
                )
              )
              .filter((_, coords) => coords.exists(coordinateContainsSymbol))
              .map((partNumber, _) => partNumber)
              .toList

          partNumbers ++ foundPartNumbersInLine
      .sum

  override lazy val pt2: Int =
    charMatrix
      .zipWithIndex
      .foldLeft(List[Int]()):
        case (partNumbers, (lineChars, index)) =>
          val foundPartNumbersInLine =
            gearPattern
              .findAllMatchIn(lineChars.mkString)
              .map(m =>
                calculateAdjacentCharacterCoordinates(m.start, m.end, index)
                  .filter(coordinateContainsDigit)
                  .map(getPartNumberOnCoordinate)
                  .distinct
              )
              .filter(_.length == 2)
              .map(_.product)
              .toList

          partNumbers ++ foundPartNumbersInLine
      .sum
