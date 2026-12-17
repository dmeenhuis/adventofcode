package adventofcode
package aoc2026

import adventofcode.utilities.Grid
import utilities.AdventOfCode.*

object Day03 extends AdventOfCode(Prod):
  private val forest: Grid[Char] = Grid.unit(input.linesIterator.map(_.toVector).toVector)
  private val trees = forest.iterateWithIndex.collect { case (x, y, '#') => (x, y) }.toSet
  private val treeList = trees.toVector

  override lazy val pt1: Int =
    val hits = for
      (x1, y1) <- treeList
      (x2, y2) <- treeList
      if y1 == y2 && x2 > x1
      side = x2 - x1
      if trees((x1, y1 + side)) && trees((x2, y2 + side))
    yield ()
    hits.size

  override lazy val pt2: Int =
    val hits = for
      (x1, y1) <- treeList
      (x2, y2) <- treeList
      if (x1, y1) != (x2, y2)
      (dx, dy) = (x2 - x1, y2 - y1)
      // rotate the side vector (dx, dy) by 90° to get (-dy, dx)
      if trees((x2 - dy, y2 + dx)) && trees((x1 - dy, y1 + dx))
    yield ()
    hits.size / 4

