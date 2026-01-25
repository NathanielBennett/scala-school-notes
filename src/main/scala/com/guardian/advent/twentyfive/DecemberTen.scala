package com.guardian.advent.twentyfive

import com.guardian.advent.twentyfour.{PuzzleSolution, PuzzleTest, Solver}
import com.guardian.advent.{AdventOfCodeParser, DecemberTwentyFive}

import scala.annotation.tailrec
import scala.util.Try

case class LightMachine(indicatorLights: Seq[Boolean], buttons: List[(List[Int], Int)], joltages: List[Int] ) {
  lazy val lightIndies = indicatorLights.zipWithIndex.filter { case (on, _) => on }.map{ case(_, i) => i }.toSet
  lazy val buttonIndexes = buttons.map{ case(_, index) => index }
  def buttonIterator(index: Int): Option[Iterator[Int]] = buttons.find{ case(_, buttonIndex) => index == buttonIndex }.map{ case(buttons, _) => buttons.iterator }
}

trait DecemberTenParser extends AdventOfCodeParser[LightMachine, List[LightMachine]] {

  override def lineParser(line: String): Option[LightMachine] = Try {

     line match {
        case s"[$lightsStr] $buttonsStr {$joltagesStr}" =>
          val indicatorLights = lightsStr.map{ ch => ch == '#' }.toSeq
          val buttons = buttonsStr.split(" ").toList
            .map{ s => s.stripPrefix("(").stripSuffix(")").trim.split(",").toList }
            .flatMap { sl =>  Try { sl.map(_.toInt) }.toOption}

          val joltages = joltagesStr.flatMap { ch => Try(s"$ch".toInt).toOption }.toList
          LightMachine(indicatorLights, buttons.zipWithIndex, joltages)
    }
  }.toOption

  override def sequenceToCollection(seq: Seq[LightMachine]): List[LightMachine] = seq.toList
}

trait DecemberTen extends DecemberTwentyFive[Int, List[LightMachine], Int] with DecemberTenParser {

  override def day: Int = 10
  override def solver: Solver[Int, Int] = listTotalSolver(0)

  protected def nextPressesIterator(base: List[Int], current: Iterator[List[Int]] = Iterator.empty): Iterator[List[Int]] = {
    if(current.isEmpty) base.iterator.map { i => List(i) }
    else
      current.flatMap{ curr => base.filter{ next => next != curr.last } map{ next => curr ::: List(next) } }
        .map{ buttonIndexes => buttonIndexes.toSet }
        .distinct
        .map(_.toList)
  }
}

trait DecemberTenPartOne extends DecemberTen {

  override def rawSolution: List[Int] = rawInput.map { lightMachine => iterateThroughPressGroups(lightMachine) }

  @tailrec
  final def iterateThroughPressGroups(lightMachine: LightMachine, buttonPresses: Int = 1, current: Iterator[List[Int]] = Iterator.empty): Int = {
    val (pressIterationTest, pressIterationGenerate)  = nextPressesIterator(lightMachine.buttonIndexes, current).duplicate
    val solved = tryButtonsForDepth(pressIterationTest, lightMachine)
    if(solved) buttonPresses
    else iterateThroughPressGroups(lightMachine, buttonPresses + 1, pressIterationGenerate)
  }


  @tailrec
  final def tryButtonsForDepth(presses: Iterator[List[Int]], lightMachine: LightMachine): Boolean = {
    if(presses.isEmpty) false
    else {
      val next = presses.next()
      val nextPress =  next.flatMap{ lightIndex => lightMachine.buttons.find{ case(_, index) => lightIndex == index } }
        .flatMap{ case(lights, _) => lights }.iterator
        .groupMapReduce(identity){ _ => 1 }{ case(a, b) => a + b }
        .filter{ case(_, pressed) => pressed % 2 == 1 }

      nextPress.keySet == lightMachine.lightIndies  || tryButtonsForDepth(presses, lightMachine)
    }
  }
}

object DecemberTenPartOneTest extends DecemberTenPartOne with PuzzleTest with App
object DecemberTenPartOneSolution extends DecemberTenPartOne with PuzzleSolution with App