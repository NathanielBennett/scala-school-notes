package com.guardian.advent.twentyfive

import com.guardian.advent.{DecemberTwentyFive, SolutionHelpers}
import com.guardian.advent.parsers.IntegerTupleParser
import com.guardian.advent.twentyfour.{PuzzleSolution, PuzzleTest, Solver}

import scala.annotation.tailrec

trait DecemberNineParser extends IntegerTupleParser {

  override def lineParser(line: String): Option[(Int, Int)] = {
    val l = line.toStringList(',')
    listToTuple(l)
  }
}

trait DecemberNine extends DecemberTwentyFive[Long, List[(Int, Int)], Long] with DecemberNineParser {

  override def day: Int = 9

  override def solver: Solver[Long, Long] = listMaxSolver

  protected def ranges(seatPair: ((Int, Int), (Int, Int))): (Range, Range) = {
    val (a, b) = seatPair
    val xRange = range(a.left, b.left)
    val yRange = range(a.right, b.right)
    (xRange, yRange)
  }

  protected def range(a: Int, b: Int):  Range = {
     val (min, max) = minMax(a, b)
    (min to max)
  }

  protected def minMax(a: Int, b: Int): (Int, Int) = {
    if (a <= b) (a, b)
    else (b, a)
  }

  protected def area(xRange: Range, yRange: Range): Long = {
    xRange.size.toLong * yRange.size
  }
}

trait DecemberNinePartOne extends DecemberNine {

  override def rawSolution: List[Long] = {

    val seatPairs = rawInput.uniquePairs

    seatPairs.map { seatPair =>
      val (xRange, yRange) = ranges(seatPair)
      area(xRange, yRange)
    }
  }
}

object DecemberNinePartOneTest extends DecemberNinePartOne with PuzzleTest
object DecemberNinePartOneSolution extends DecemberNinePartOne with PuzzleSolution

trait DecemberNinePartTwo extends DecemberNine {

   def rawSolution: List[Long] = {

     val seats = seatSet(rawInput)
     for {
        seatPair <- rawInput.uniquePairs
        (rangeX, rangeY) <- rectangleIsContained(seats, seatPair)
     } yield area(rangeX, rangeY)
  }

  private def seatSet(greenSeats: List[(Int, Int)]): List[(Int, List[Range])] = {

     def updateSeatRangesForRow(newRangeBoundaries: (Int, Int), currentRanges: List[(Int, Int)]): List[(Int, Int)] = {
       currentRanges match {
         case Nil => List(newRangeBoundaries)
         case head :: tail => if(head.left == newRangeBoundaries.left) newRangeBoundaries :: tail else newRangeBoundaries :: currentRanges
       }
     }

     @tailrec
     def seatRangesForRow(seats: List[Int], maybeLastSeatCurrentRangeStart: Option[(Int, Int)] = None, inside: Boolean = true, acc: List[(Int, Int)] = List.empty): List[Range] = {
       maybeLastSeatCurrentRangeStart match {
         case None => seatRangesForRow(seats.tail, seats.headOption.map{ head => (head, head) }, true, acc)
         case Some(lastSeatCurrentRangeStart) => seats match {
           case Nil => acc.map{ case(start, end) =>  (start to end) }
           case head :: tail =>
             val (lastSeat, currentRangeStart) = lastSeatCurrentRangeStart
             val (updatedLastSeatRangeStart, nextAcc, stillInside) =
               if (head - lastSeat == 1) {
                  val nextAcc = updateSeatRangesForRow((currentRangeStart, head), acc)
                 (Some(head, currentRangeStart), nextAcc, true)
               } else if (inside) {
                 val nextAcc = updateSeatRangesForRow((currentRangeStart, head), acc)
                 (Some(head, currentRangeStart), nextAcc, true)
               } else { (Some(head, head), acc, true) }

            seatRangesForRow(tail, updatedLastSeatRangeStart, stillInside, nextAcc )
         }
       }
     }

     val boundary = boundarySeats(greenSeats)
     boundary.groupBy { case (_, row) => row }
      .map { case(row, seats) => (row, seats.sortBy(_.left) ) }
      .toList
      .sortBy { case(row, _) => row }
      .map { case(row, boundarySeats) =>
        val rangesForRow = seatRangesForRow(boundarySeats.map(_.left))
        (row, rangesForRow)
      }
  }

  private def boundarySeats(greenSeats: List[(Int, Int)]): List[(Int, Int)] = {

    def setFor(currentSeat: (Int, Int), lastSeat: (Int, Int)): List[(Int, Int)] = {
      val (lastSeatPos, lastRow) = lastSeat
      val (currentSeatPos, currentRow) = currentSeat
      val nextSeats = {
        if (currentRow == lastRow) range(lastSeatPos, currentSeatPos).map { seat => (seat, currentRow) }
        else range(lastRow, currentRow).map{ row => (currentSeatPos, row)}
      }.toList
      nextSeats
    }

    @tailrec
    def loop(seats: List[(Int, Int)], lastSeat: Option[(Int, Int)] = None, acc: List[(Int, Int)] = List.empty): List[(Int, Int)] = {
      if (lastSeat.isEmpty) loop(seats.tail, seats.headOption)
      else
        seats match {
          case Nil => acc.distinct
          case head :: tail =>
            val nextSeats = lastSeat.map { last => setFor(head, last) }.getOrElse(List.empty)
            loop(tail, Some(head), nextSeats ::: acc)
        }
    }

    val loopedGreenSeats = greenSeats.headOption.map { head => greenSeats ::: List(head) }.getOrElse(List.empty)
    loop(loopedGreenSeats)
  }

  def rectangleIsContained(seats: List[(Int, List[Range])], seatPair: ((Int, Int), (Int, Int)) ): Option[(Range, Range)] = {

    val (rangeX, rangeY) = ranges(seatPair.left, seatPair.right)

    def checkRow(rows: List[List[Range]]) : Option[(Range, Range)] = rows match {
        case Nil => Some(rangeX, rangeY)
        case head :: tail =>
          val rowGood = head.exists { r => r.contains(rangeX.min) && r.contains(rangeX.max) }
          if( rowGood ) checkRow(tail)
          else None
      }

    val seatsToCheck = seats.filter{ case (row, _) => row >= rangeY.min && row <= rangeY.max }
      .map { case (_, seats) => seats }

    checkRow(seatsToCheck)
  }
}

object DecemberNinePartTwoTest extends DecemberNinePartTwo with PuzzleTest
object DecemberNinePartTwoSolution extends DecemberNinePartTwo with PuzzleSolution