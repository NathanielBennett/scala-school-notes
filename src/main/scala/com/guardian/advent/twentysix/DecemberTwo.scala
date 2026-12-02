package com.guardian.advent.twentysix

import com.guardian.advent.DecemberTwentySix
import com.guardian.advent.parsers.StringParser
import com.guardian.advent.twentyfour.{PuzzleSolution, PuzzleTest, Solver}

trait DecemberTwo extends DecemberTwentySix[Int, List[String], Int] with StringParser {

  override val day: Int = 2
  override def solver: Solver[Int, Int] = listTotalSolver(0)

  def program: List[Char] = rawInput.mkString("").toList

  val wayPoints = "roygbv".toList.zipWithIndex
  val wayPointMap = wayPoints.toMap
  val maxMove = wayPointMap.maxBy{ case(_, move) => move }._2

  private def getWayPointPositions(currentWayPoint: Char, nextWayPoint: Char): (Int, Int) = {
    (for {
      currentPosition <- wayPointMap.get(currentWayPoint)
      nextPosition <- wayPointMap.get(nextWayPoint)
    } yield (currentPosition, nextPosition)).getOrElse((0,0)) //even though it will never happen
  }

  protected def getMovesForProgram(aProgram: List[Char]) : List[Int] = {
    val (_, moves)  = aProgram.foldLeft(('r', List[Int]())) {
      case (a, nextWayPoint) =>

        val (currentWayPoint, moves) = a
        val nextMove = getWayPointPositions(currentWayPoint, nextWayPoint) match {
          case(a, b) if a == b => wayPoints.size
          case(a, b) if (a < b) => b - a
          case(a, b) if (a > b) =>
            maxMove - a + wayPoints.count { case (_, movesForWayPoint) => movesForWayPoint <= b  }
        }
        (nextWayPoint, nextMove :: moves)
    }
    moves
  }
}

trait DecemberTwoPartOne extends DecemberTwo {

  override def rawSolution: List[Int] = getMovesForProgram(program)
}

object DecemberTwoPartOneTest extends DecemberTwoPartOne with PuzzleTest
object DecemberTwoPartOneSolution extends DecemberTwoPartOne with PuzzleSolution

trait DecemberTwoPartTwo extends DecemberTwo {

  val wayStationOrdering: List[Char] = List('r','v', 'b', 'g', 'y', 'o')

  override def rawSolution: List[Int] = {
    val groupedInstructions = program.groupBy{ ch => ch }
    val rearrangedProgram = wayStationOrdering.flatMap {
      wayPointColour => groupedInstructions.get(wayPointColour)
    }.flatten

    getMovesForProgram(rearrangedProgram)
  }
}

object DecemberTwoPartTwoTest extends DecemberTwoPartTwo with PuzzleTest {
  override def program: List[Char] = "rybryb".toList
}

object DecemberTwoPartTwoSolution extends DecemberTwoPartTwo with PuzzleSolution
