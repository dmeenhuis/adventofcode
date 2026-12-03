package adventofcode
package aoc2023

import utilities.AdventOfCode.*

object Day02 extends AdventOfCode(Prod):
  case class GameSet(
    var numRedCubes: Int = 0,
    var numGreenCubes: Int = 0,
    var numBlueCubes: Int = 0
  ):
    def assignValues(color: String, numCubes: Int): GameSet =
      color match
        case "red"   => numRedCubes = numCubes
        case "green" => numGreenCubes = numCubes
        case "blue"  => numBlueCubes = numCubes
      this

    def isValid(config: GameConfiguration): Boolean =
      numRedCubes <= config.numRedCubes &&
        numGreenCubes <= config.numGreenCubes &&
        numBlueCubes <= config.numBlueCubes

  case class PlayedGame(id: Int, sets: Seq[GameSet]):
    def isValid(config: GameConfiguration): Boolean =
      sets.forall(s => s.isValid(config))

    def minimumSetOfCubesPower(): Int =
      val (minRedCubes, minGreenCubes, minBlueCubes) = minNumberOfCubesRequired()
      minRedCubes * minGreenCubes * minBlueCubes

    private def minNumberOfCubesRequired(): (Int, Int, Int) =
      (
        sets.map(_.numRedCubes).max,
        sets.map(_.numGreenCubes).max,
        sets.map(_.numBlueCubes).max
      )

  case class GameConfiguration(
    numRedCubes: Int,
    numGreenCubes: Int,
    numBlueCubes: Int
  )

  // Game 1: 3 blue, 4 red; 1 red, 2 green, 6 blue; 2 green
  def parseGameFromLine(line: String): PlayedGame =
    val (gameIdData, playedSetsData) =
      line.split(":").map(_.trim) match
        case Array(id, sets) => (id, sets)
        case _               => sys.error(s"Invalid line: $line")

    val gameId =
      "Game ([0-9]+)".r.findFirstMatchIn(gameIdData) match
        case Some(m) => m.group(1).toInt
        case None    => 0

    val gameSetRegex = "([0-9]+) ([a-zA-Z]+)".r
    val sets =
      playedSetsData
        .split(";")
        .map(_.trim)
        .map: set =>
          gameSetRegex
            .findAllMatchIn(set)
            .map(m => (m.group(1).toInt, m.group(2)))
            .foldLeft(GameSet()):
              case (gameSet, (numCubes, color)) =>
                gameSet.assignValues(color, numCubes)

    PlayedGame(gameId, sets.toSeq)

  val gameConfig: GameConfiguration =
    GameConfiguration(numRedCubes = 12, numGreenCubes = 13, numBlueCubes = 14)

  val games: Vector[PlayedGame] =
    input.linesIterator.map(parseGameFromLine).toVector

  override lazy val pt1: Int =
    games.filter(_.isValid(gameConfig)).map(_.id).sum

  override lazy val pt2: Int =
    games.map(_.minimumSetOfCubesPower()).sum
