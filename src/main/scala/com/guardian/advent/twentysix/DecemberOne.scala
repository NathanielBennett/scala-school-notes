package com.guardian.advent.twentysix

import com.guardian.advent.{DecemberTwentySix, SolutionHelpers}
import com.guardian.advent.parsers.IntegerParser
import com.guardian.advent.twentyfour.{IntListProductSolver, PuzzleSolution, PuzzleTest, Solver}

trait DecemberOne extends DecemberTwentySix[Int, List[Int], Int] with IntegerParser with SolutionHelpers {

  override val day = 1

  override def solver: Solver[Int, Int] = new IntListProductSolver {}

  def thingyBobIdCounts: List[Int] = {
    rawInput
      .groupMapReduce(identity){ _ => 1 }{ case(a, b) => a + b }
      .toList
      .sortBy { case(_, idCount) => idCount }
      .map{ case(id, _) => id}
  }
}

trait DecemberOnePartOne extends DecemberOne {
  override def rawSolution: List[Int] = thingyBobIdCounts.takeRight(3)
}

object DecemberOnePartOneTest extends DecemberOnePartOne with PuzzleTest
object DecemberOnePartOneSolution extends DecemberOnePartOne with PuzzleSolution

trait DecemberOnePartTwo extends DecemberOne {
  override def rawSolution: List[Int] = thingyBobIdCounts.take(3)
}

object DecemberOnePartTwoTest extends DecemberOnePartTwo with PuzzleTest
object DecemberOnePartTwoSolution extends DecemberOnePartTwo with PuzzleSolution

