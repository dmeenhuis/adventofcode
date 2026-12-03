package adventofcode
package aoc2024

import utilities.AdventOfCode.*

object Day09 extends AdventOfCode(Prod):
  val diskMap: Vector[Int] =
    input
      .linesIterator
      .mkString
      .map(_.asDigit)
      .toVector
      .zipWithIndex
      .foldLeft(Vector[Int]()):
        case (acc, (num, index)) if index % 2 == 0 =>
          acc ++ Vector.fill(num)(index / 2)
        case (acc, (num, _)) => acc ++ Vector.fill(num)(-1)

  def checksum(input: Vector[Int]): Long =
    input
      .zipWithIndex
      .foldLeft(0L):
        case (acc, (num, index)) =>
          if num == -1 then acc else acc + (num * index)

  override lazy val pt1: Long =
    val defragmented =
      diskMap.foldRight(diskMap): (num, acc) =>
        acc.indexOf(-1) match
          case n if n > -1 => acc.updated(n, num).dropRight(1)
          case _           => acc

    checksum(defragmented)

  override lazy val pt2: Long =
    val (compacted, _) =
      diskMap.foldRight((diskMap, 0)):
        case (_, (acc, currentIndex)) =>
          if currentIndex >= diskMap.size - 1 then (acc, currentIndex)
          else if acc(diskMap.size - currentIndex - 1) == -1 then
            (acc, currentIndex + 1)
          else
            val reversed = acc.reverse.drop(currentIndex)
            val first    = reversed.head
            val file     = reversed.takeWhile(n => n == first)
            val updated  =
              acc.indexOfSlice(Vector.fill(file.size)(-1)) match
                case n if n > -1 && n < diskMap.size - currentIndex =>
                  acc
                    .patch(n, file, file.size)
                    .patch(
                      diskMap.size - currentIndex - file.size,
                      Vector.fill(file.size)(-1),
                      file.size
                    )
                case _ => acc
            (updated, currentIndex + file.size)

    checksum(compacted)
