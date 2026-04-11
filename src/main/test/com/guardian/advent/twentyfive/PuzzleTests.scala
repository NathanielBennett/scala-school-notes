package com.guardian.advent.twentyfive

import com.guardian.advent.DecemberTwentyFive
import com.guardian.advent.grid.{CharGrid, GridEntry}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest._
import flatspec._
import matchers._



class PuzzleTests extends AnyFlatSpec with should.Matchers {

  "day one" should "return the correct values" in new TestRunner[Int, List[(String, Int)], Int] {
    override def testsAndExpected: List[(DecemberOne, Int)] = List(
      (DecemberOnePartOneTest, 3),
      (DecemberOnePartOneSolution, 1165),
      (DecemberOnePartTwoTest, 6),
      (DecemberOnePartTwoSolution, 6496),
    )
    this.run()
  }

  "day two" should "return the correct values" in new TestRunner[Long, List[(Long, Long)], Long] {
    override def testsAndExpected: List[(DecemberTwo, Long)] = List(
      (DecemberTwoPartOneTest, 1227775554L),
      (DecemberTwoPartOneSolution, 19128774598L),
      (DecemberTwoPartTwoTest, 4174379265L),
      (DecemberTwoPartTwoSolution, 21932258645L),
    )
    this.run()
  }

  "day three" should "return the correct values" in  {

      val partOne = new TestRunner[Int, List[List[Int]], Int] {
        override def testsAndExpected: List[(DecemberTwentyFive[Int, List[List[Int]], Int], Int)] = List(
          (DecemberThreePartOneTest, 357),
          (DecemberThreePartOneSolution, 16812)
        )
      }

     val partTwo = new TestRunner[Long, List[List[Int]], Long] {
      override def testsAndExpected: List[(DecemberTwentyFive[Long, List[List[Int]], Long], Long)] = List(
        (DecemberThreePartTwoTest, 3121910778619L),
        (DecemberThreePartTwoSolution, 166345822896410L),
      )
     }
    partOne.run()
    partTwo.run()
  }

  "Day 4" should "return the correct values" in new TestRunner[Int, CharGrid, Int] {
    override def testsAndExpected: List[(DecemberTwentyFive[Int, CharGrid, Int], Int)] = List(
      (DecemberFourPartOneTest, 13),
      (DecemberFourPartOneSolution, 1480),
      (DecemberFourPartTwoTest, 43),
      (DecemberFourPartTwoSolution, 8899)
    )

    this.run()
  }

  "Day 5" should "return the correct values" in {

    new TestRunner[Int, (List[(Long, Long)], List[Long]), Long] {
      override def testsAndExpected: List[(DecemberTwentyFive[Int, (List[(Long, Long)], List[Long]), Long], Int)] = List(
        (DecemberFivePartOneTest, 3),
        (DecemberFivePartOneSolution, 840),
      )
    }.run()

    new TestRunner[Long, (List[(Long, Long)], List[Long]), Long] {
      override def testsAndExpected: List[(DecemberTwentyFive[Long, (List[(Long, Long)], List[Long]), Long], Long)] = List(
        (DecemberFivePartTwoTest, 14L),
        (DecemberFivePartTwoSolution, 359913027576322L)
      )
    }.run()
  }

  "Day 6" should "return the correct values" in new TestRunner[Long, (List[String], List[(Char, Int)]), Long] {
    override def testsAndExpected: List[(DecemberTwentyFive[Long, (List[String], List[(Char, Int)]), Long], Long)] =
      List(
        (DecemberSixPartOneTest, 4277556L),
        (DecemberSixPartOneSolution, 5552221122013L),
        (DecemberSixPartTwoTest, 3263827L),
        (DecemberSixPartTwoSolution, 11371597126232L),
      )
    this.run()
  }

  "Day 7" should "return the correct values" in {
    new TestRunner[Int, CharGrid, GridEntry[Char]] {
      override def testsAndExpected: List[(DecemberTwentyFive[Int, CharGrid, GridEntry[Char]], Int)] = List(
        (DecemberSevenPartOneTest, 21),
        (DecemberSevenPartOneSolution, 1609),
      )
    }.run()

    new TestRunner[Long, CharGrid, Long] {
      override def testsAndExpected: List[(DecemberTwentyFive[Long, CharGrid, Long], Long)] = List((DecemberSevenPartTwoTest, 40),
       (DecemberSevenPartTwoSolution, 12472142047197L),
      )
    }.run()
  }

  "Day 8" should "return the correct values" in new TestRunner[Int, List[(Int, Int, Int)], Int] {
    override def testsAndExpected: List[(DecemberTwentyFive[Int, List[(Int, Int, Int)], Int], Int)] = List(
      (DecemberEightPartOneTest, 40),
      (DecemberEightPartOneSolution, 54600),
      (DecemberEightPartTwoTest, 25272),
      (DecemberEightPartTwoSolution, 107256172),
    )

    this.run()
  }

  "Day 9" should "return the correct values" in new TestRunner[Long, List[(Int, Int)], Long] {
    override def testsAndExpected: List[(DecemberTwentyFive[Long, List[(Int, Int)], Long], Long)] =
      List(
        (DecemberNinePartOneTest, 50L),
        (DecemberNinePartOneSolution, 4750297200L),
        (DecemberNinePartTwoTest, 24L),
  //      (DecemberNinePartTwoSolution, 1578115935L),

      )
      this.run()
  }

  "Day 10" should "return the correct values" in new TestRunner[Int, List[LightMachine], Int] {
    override def testsAndExpected: List[(DecemberTwentyFive[Int, List[LightMachine], Int], Int)] = List(
      (DecemberTenPartOneTest, 7),
      (DecemberTenPartOneSolution, 447),
      /*    (DecemberTenPartOneTest, 7),
            (DecemberTenPartTwoTest, 33),
            (DecemberTenPartOneSolution, 447),
             (DecemberTenPartTwoSolution, 33), */
  )
  this.run()
}

trait TestRunner[A, B, C] {

  def testsAndExpected: List[(DecemberTwentyFive[A,B,C], A)]

  def run(): Unit = {
     testsAndExpected.foreach{
       case (puzzle, expectedSolution) => puzzle.solve shouldBe expectedSolution
    }
  }
}
}
