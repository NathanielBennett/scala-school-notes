package com.guardian.advent.twentyfive

import com.guardian.advent.{AdventOfCodeGridParser, DecemberTwentyFive}
import com.guardian.advent.grid.{CharGrid, Direction, East, GridEntry, South, Space, Start, West, Block => Splitter}
import com.guardian.advent.twentyfour.Solver

import scala.util.Try

trait DecemberSevenParser extends AdventOfCodeGridParser[Char, CharGrid] {
  override def entryParser(x: Int, y: Int, value: Char): Option[GridEntry[Char]] = Try {
    value match {
      case 'S' => Start(x, y, value, South)
      case '.' => Space(x, y, value)
      case '^' => Splitter(x, y, value)
    }
  }.toOption

  override def gridMaker(entries: Set[GridEntry[Char]]): CharGrid = CharGrid(entries)
}

trait DecemberSeven extends DecemberTwentyFive[Int, CharGrid, GridEntry[Char]] with DecemberSevenParser {

  override def day: Int = 7
  override def solver: Solver[GridEntry[Char], Int] = listSizeSolver

  val splitDirections: List[Direction] = List(East, West)

  val grid = rawInput

  protected def getSplits(currentBeams: List[GridEntry[Char]], nextRowIndex: Int = 1, acc: List[GridEntry[Char]] = List.empty ): List[GridEntry[Char]] = {
    val nextRow = grid.getRow(nextRowIndex)
    if (nextRow.isEmpty) acc.distinct
    else {
      val nextCurrentBeams = currentBeams.flatMap {
        beam => Try{nextRow(beam.xPosition)}.toOption
          .collectFirst {
            case splitter: Splitter => grid.getNeighbours(splitter, splitDirections)
            case space: Space => List(space)
          }
      }.flatten
      
    }

  }

}
