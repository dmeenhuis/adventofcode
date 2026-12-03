package adventofcode
package aoc2023

import utilities.AdventOfCode.*

object Day05 extends AdventOfCode(Prod):
  val lines: Vector[String] = input.linesIterator.toVector

  // Part 1

  case class SourceDestinationMap(
    sourceRangeStart: Long,
    destinationRangeStart: Long,
    rangeLength: Long
  ):
    def sourceToDestination(source: Long): Option[Long] =
      if source >= sourceRangeStart && source <= (sourceRangeStart + rangeLength)
      then Some(destinationRangeStart + source - sourceRangeStart)
      else None

  case class DestinationCategory(
    source: String,
    destination: String,
    maps: Seq[SourceDestinationMap]
  ):
    def sourceToDestination(source: Long): Long =
      maps.map(_.sourceToDestination(source)).find(_.isDefined).flatten match
        case Some(value) => value
        case None        => source

  override lazy val pt1: Long =
    val isLineWithNumbers = "^([\\d]+\\s?){1,}$".r

    val (seeds, categories) =
      lines
        .zipWithIndex
        .foldLeft((Vector[Long](), Vector[DestinationCategory]())):
          case ((seeds, categories), (line, index)) =>
            line match
              case s"seeds: $seedsInput" =>
                (seeds ++ seedsInput.split(' ').map(_.trim.toLong), categories)
              case s"$source-to-$destination map:" =>
                val maps =
                  lines
                    .drop(index + 1)
                    .takeWhile(isLineWithNumbers.matches)
                    .map:
                      case s"$destinationRangeStart $sourceRangeStart $rangeLength" =>
                        SourceDestinationMap(
                          sourceRangeStart.toLong,
                          destinationRangeStart.toLong,
                          rangeLength.toLong
                        )
                (
                  seeds,
                  categories :+ DestinationCategory(source, destination, maps)
                )
              case _ => (seeds, categories)

    val seedLocations = seeds.map: seed =>
      var category         = categories.find(c => c.source == "seed")
      var sourceValue      = seed
      var destinationValue = 0L

      while category.isDefined do
        destinationValue = category.get.sourceToDestination(sourceValue)
        sourceValue = destinationValue

        category = categories.find(c => c.source == category.get.destination)

      destinationValue

    seedLocations.min

  // Part 2

  val maxValue: Long = Long.MaxValue / 10

  case class MapRange(destination: Long, source: Long, length: Long):
    def overlap(sourceRange: MapRange): MapRange =
      if sourceRange.destination <= source then
        val sourceLengthLeft =
          sourceRange.length - (source - sourceRange.destination)
        MapRange(
          source = source,
          destination = destination,
          length = Math.min(length, sourceLengthLeft)
        )
      else
        val lengthLeft = length - (sourceRange.destination - source)
        MapRange(
          source = sourceRange.destination,
          destination = destination + (sourceRange.destination - source),
          length = Math.min(lengthLeft, sourceRange.length)
        )

  case class Almanac(
    seeds: Vector[Long],
    maps: Map[String, Vector[MapRange]],
    sequence: Vector[String]
  ):
    def endNumbers: Vector[Long] =
      sequence.foldLeft(seeds): (numbers, item) =>
        numbers.map(number =>
          maps(item).reverse.dropWhile(_.source > number).headOption match
            case None        => number
            case Some(range) =>
              val diff = number - range.source
              if diff > range.length then number else range.destination + diff
        )

    def endNumbers2: Vector[MapRange] =
      val seedRanges: Vector[MapRange] =
        seeds
          .grouped(2)
          .map:
            case Vector(start, length) => MapRange(start, start, length)
            case other                 => sys.error(s"Uneven seeds: $other")
          .toVector

      sequence.foldLeft(seedRanges): (ranges, item) =>
        ranges.flatMap(range =>
          maps(item)
            .dropWhile(r => r.source + r.length < range.destination)
            .reverse
            .dropWhile(r => r.source > range.destination + range.length)
            .reverse
            .map(_.overlap(range))
            .filter(_.length > 0)
        )

    def withMissingRanges: Almanac = copy(
      maps = maps.map: (key, ranges) =>
        val leading = Vector(MapRange(-1, -1, ranges.head.source + 1))
        val gaps    =
          ranges
            .sliding(2)
            .flatMap:
              case Vector(r1, r2) if r2.source == r1.source + r1.length =>
                None
              case Vector(r1, r2) =>
                Some(
                  MapRange(
                    r1.source + r1.length,
                    r1.source + r1.length,
                    r2.source - (r1.source + r1.length)
                  )
                )
              case _ => None
        val trailing = Vector(
          MapRange(
            ranges.last.source + ranges.last.length,
            ranges.last.source + ranges.last.length,
            maxValue - (ranges.last.source + ranges.last.length)
          )
        )

        key -> (leading ++ ranges ++ gaps ++ trailing).sortBy(_.source)
    )

  override lazy val pt2: Long =
    val almanac =
      lines.foldLeft(Almanac(Vector.empty, Map.empty, Vector.empty)):
        case (soFar, "") => soFar
        case (soFar, s"seeds: $seeds") =>
          soFar.copy(seeds = seeds.split(" ").toVector.map(_.toLong))
        case (soFar, s"$_-to-$target map:") =>
          soFar.copy(sequence = soFar.sequence.appended(target))
        case (soFar, mapRange) =>
          val splitted = mapRange.split(" ")
          val range    =
            MapRange(splitted(0).toLong, splitted(1).toLong, splitted(2).toLong)
          soFar.copy(
            maps = soFar
              .maps
              .updated(
                soFar.sequence.last,
                soFar
                  .maps
                  .getOrElse(soFar.sequence.last, Vector.empty)
                  .appended(range)
                  .sortBy(_.source)
              )
          )

    almanac.withMissingRanges.endNumbers2.minBy(_.destination).destination
