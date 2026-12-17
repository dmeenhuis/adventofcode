package adventofcode
package aoc2026

import utilities.AdventOfCode.*

case class Barcode(chars: Vector[Char]) {
  private val distinct = chars.distinct.filter(_ != '?')

  private def optionsAt(j: Int, p: Int): Vector[Char] =
    val seen = (j until chars.size by p).map(chars).filter(_ != '?').distinct.toVector
    if seen.isEmpty then distinct.take(1) // no real letter in this group, so any one letter will do
    else seen

  private def resolveWildcards(input: Vector[Char]): Vector[String] = {
    val vs = input.zipWithIndex.map:
      case ('?', j) => optionsAt(j, input.size)
      case (c, _) => Vector(c)

    if vs.exists(_.size > 1) then Vector.empty
    else
      vs.foldLeft(Vector("")) { (acc, options) =>
        for {
          prefix <- acc
          c <- options
        } yield prefix + c
      }
  }

  def matches(instructions: Vector[Char]): Boolean = {
    val reps = Math.ceil(chars.size / instructions.size.toDouble).toInt

    distinct.isEmpty || resolveWildcards(instructions).exists(opt => {
      val testValue = opt.repeat(reps).take(chars.size)

      chars.zip(testValue).forall:
        case ('?', _) => true
        case (a, b) => a == b
    })
  }
}

object Day04 extends AdventOfCode(Prod):
  private val barcodes = input.linesIterator.map(_.toVector).toVector

  override lazy val pt1: Int = barcodes.map { chars =>
    val barcode = Barcode(chars)
    (1 to chars.size).find(i => barcode.matches(chars.take(i))).getOrElse(0)
  }.sum

  override lazy val pt2: Int = {
    val longBarcode = barcodes.flatten
    val barcode = Barcode(longBarcode)
    (1 to longBarcode.size).find(i => barcode.matches(longBarcode.take(i))).getOrElse(0)
  }

