package com.guardian.advent.twentysix

import com.guardian.advent.{DecemberTwentyFive, DecemberTwentySix}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest._
import flatspec._
import matchers._

class PuzzleTests extends AnyFlatSpec with should.Matchers {

  "Day one" should "return the correct values" in new TestRunner[Int, List[Int], Int] {
    override def testsAndExpected: List[(DecemberTwentySix[Int, List[Int], Int], Int )] = List(
      (DecemberOnePartOneTest, 186276),
      (DecemberOnePartOneSolution, 236505828),
      (DecemberOnePartTwoTest, 193050),
      (DecemberOnePartTwoSolution, 275757876),
    )
    this.run()
  }

  "Day Two" should "return the correct values" in new TestRunner[Int, List[String], Int] {
    override def testsAndExpected: List[(DecemberTwentySix[Int, List[String], Int], Int)] = List(
      (DecemberTwoPartOneTest, 16),
      (DecemberTwoPartOneSolution, 3681),
      (DecemberTwoPartTwoTest, 32),
      (DecemberTwoPartTwoSolution, 5935),
    )
    this.run()
  }

  trait TestRunner[A, B, C] {

    def testsAndExpected: List[(DecemberTwentySix[A,B,C], A)]

    def run(): Unit = {
      testsAndExpected.foreach {
        case (puzzle, expectedSolution) => puzzle.solve shouldBe expectedSolution
      }
    }
  }

}
