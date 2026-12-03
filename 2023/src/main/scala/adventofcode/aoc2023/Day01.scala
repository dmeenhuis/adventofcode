package adventofcode
package aoc2023

import utilities.AdventOfCode.*

object Day01 extends AdventOfCode(Prod):
  val lines: Vector[String] =
    input.linesIterator.toVector

  val wordDigits: List[(String, Int)] = List(
    ("one", 1),
    ("two", 2),
    ("three", 3),
    ("four", 4),
    ("five", 5),
    ("six", 6),
    ("seven", 7),
    ("eight", 8),
    ("nine", 9)
  )

  case class WordMatch(word: String, digit: Int, index: Int)

  def replaceLast(input: String, matchOn: String, replaceWith: String): String =
    input.reverse.replaceFirst(matchOn.reverse, replaceWith.reverse).reverse

  def convertLineToDigits(line: String, direction: String): String =
    wordDigits
      .foldLeft(List[WordMatch]()):
        case (acc, (word, digit)) =>
          val matches = word.r.findAllMatchIn(line)
          acc ++ matches.map(m => WordMatch(word, digit, m.start)).toList
      .sortWith((a, b) =>
        if direction == "ltr" then a.index.compareTo(b.index) < 0
        else a.index.compareTo(b.index) > 0
      )
      .foldLeft(line):
        case (acc, WordMatch(word, digit, _)) =>
          if direction == "ltr" then acc.replaceFirst(word, digit.toString)
          else replaceLast(acc, word, digit.toString)

  def findFirstDigit(charArray: Seq[Char]): String =
    charArray.find(_.isDigit).getOrElse('0').toString

  override lazy val pt1: Int =
    lines
      .map(line => (findFirstDigit(line) + findFirstDigit(line.reverse)).toInt)
      .sum

  override lazy val pt2: Int =
    lines
      .map: line =>
        (findFirstDigit(convertLineToDigits(line, "ltr")) +
          findFirstDigit(convertLineToDigits(line, "rtl").reverse)).toInt
      .sum
