package adventofcode
package aoc2026

import utilities.AdventOfCode.*

object AsInt:
  def unapply(s: String): Option[Int] = s.trim.toIntOption

enum Operation:
  private case Digit(num: Int)
  private case Multiply(num: Int)
  private case Divide(num: Int)
  private case Replace(from: Int, to: Int)
  private case Octal
  private case Backspace

  def apply(current: Long): Long = this match
    case Digit(n)       => s"$current$n".toLong
    case Multiply(n)    => current * n
    case Divide(n)      => current / n
    case Replace(f, t)  => current.toString.replace(f.toString, t.toString).toLong
    case Octal          => current.toOctalString.toLong
    case Backspace      => current / 10

object Operation:
  def fromString(input: String): Operation = input match
    case AsInt(n)                        => Digit(n)
    case s"*${AsInt(n)}"                 => Multiply(n)
    case s"/${AsInt(n)}"                 => Divide(n)
    case s"${AsInt(f)}->${AsInt(t)}"     => Replace(f, t)
    case "oct"                           => Octal
    case "bksp"                          => Backspace
    case other                           => sys.error(s"Unknown button: $other")

object Day05 extends AdventOfCode(Prod):
  private val buttons = input.linesIterator.toVector.head.split(' ').map { case s"[$btn]" => Operation.fromString(btn) }.toVector
  private val MaxValue = 10_000L

  private def press(vals: Set[Long]): Set[Long] =
    for {
      value <- vals
      btn <- buttons
      newValue = btn(value)
      if newValue < MaxValue
    } yield newValue

  override lazy val pt1: Long = Iterator.iterate(Set(0L))(press).slice(1, 4).reduce(_ ++ _).sum

  override lazy val pt2: Long =
    Iterator
      .iterate((Set.empty[Long], Set(0L))) { (seen, frontier) =>
        val reached = press(frontier)
        (seen ++ reached, reached -- seen)
      }
      .dropWhile((_, frontier) => frontier.nonEmpty)
      .next()
      ._1
      .sum
