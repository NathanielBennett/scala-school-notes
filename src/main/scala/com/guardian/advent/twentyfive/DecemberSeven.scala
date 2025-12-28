package com.guardian.advent.twentyfive

import com.guardian.advent.{AdventOfCodeGridParser, DecemberTwentyFive}
import com.guardian.advent.grid.{CharGrid, Direction, East, GridEntry, South, Space, Start, West, Block => Splitter}
import com.guardian.advent.twentyfour.{PuzzleSolution, PuzzleTest, Solver}

import scala.io.Source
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

trait DecemberSeven[A, B] extends DecemberTwentyFive[A, CharGrid, B] with DecemberSevenParser {

  override def day: Int = 7

  val splitDirections: List[Direction] = List(East, West)
  val grid = rawInput
}

trait DecemberSevenPartOne extends DecemberSeven[Int, GridEntry[Char]] {

  override def solver: Solver[GridEntry[Char], Int] = listSizeSolver

  override def rawSolution: List[GridEntry[Char]] = {
    grid.filterEntries{ entry => Option(entry).collectFirst{ case start: Start => start }.isDefined }
      .flatMap { start => getSplits(List(start)) }
  }

  protected def getSplits(currentBeams: List[GridEntry[Char]], nextRowIndex: Int = 1, acc: List[GridEntry[Char]] = List.empty ): List[GridEntry[Char]] = {
    val nextRow = grid.getRow(nextRowIndex)
    if (nextRow.isEmpty) acc
    else {
       val splitters = nextRow.collect{ case splitter: Splitter => splitter }
       val (splits, emits) = currentBeams.partition{ beam => splitters.exists{ sp => sp.xPosition == beam.xPosition} }
       val nextSplits = splitters.flatMap{ splitter => grid.getNeighbours(splitter, splitDirections) }.distinct
       val nextEmits = emits.flatMap{ emit => grid.getNeighbourByDirection(emit, South) }
       getSplits(nextSplits ::: nextEmits, nextRowIndex + 1, splits.distinct ::: acc)
    }
  }
}

object DecemberSevenPartOneTest extends DecemberSevenPartOne with PuzzleTest
object DecemberSevenPartOneSolution extends DecemberSevenPartOne with PuzzleSolution

trait DecemberSevenPartTwo extends DecemberSeven[Long, Long] {

  override def solver: Solver[Long, Long] = listTotalSolver(0L)

  override def rawSolution: List[Long] = {
    grid.filterEntries{ entry => Option(entry).collectFirst{ case start: Start => start }.isDefined }
      .flatMap { start => getPathCount(List((start, 1L))) }
  }

  private def getPathCount(currentPathCounts: List[(GridEntry[Char], Long)], nextRowIndex: Int = 1): List[Long] = {

    val nextRow = grid.getRow(nextRowIndex)
    if (nextRow.isEmpty)
      currentPathCounts.map{ case(_, pathCnt) => pathCnt.toLong }
    else {
      val splitters = nextRow.collect{ case splitter: Splitter => splitter }
      val (splits, emits) = currentPathCounts.partition { case(beam, _) => splitters.exists{ sp => sp.xPosition == beam.xPosition } }

      val nextSplits = splits.flatMap {
        case (beam, count) =>
          val columnsAfterSplit = Set(beam.xPosition - 1, beam.xPosition + 1)
          nextRow.filter{ entry => columnsAfterSplit.contains(entry.xPosition) }.map{ splitBeam => (splitBeam, count) }
      }
      val nextEmits = emits.flatMap{ case(beam, cnt) => grid.nextEntryByDirection(beam, South).map{ next => (next, cnt) } }

      val nextPathCnts = (nextSplits ++ nextEmits).groupBy{ case(entry, _) => entry }
        .map { case(entry, entriesByPath) =>
          (entry, entriesByPath.foldLeft(0L) { case(total, pathCnt) => total + pathCnt._2} )
        }.toList
      getPathCount(nextPathCnts, nextRowIndex + 1)
    }
  }
}

object DecemberSevenPartTwoTest extends DecemberSevenPartTwo with PuzzleTest
object DecemberSevenPartTwoSolution extends DecemberSevenPartTwo with PuzzleSolution

object TesterSc extends App {

  val old = Source.fromFile(s"${System.getProperty("user.home")}/tmp/requests0.txt").getLines().toList.sorted
  val newd = Source.fromFile(s"${System.getProperty("user.home")}/tmp/requests1.txt").getLines().toList.sorted
  println(old.diff(newd))

}