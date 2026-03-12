package com.guardian.advent.twentyfive

import com.guardian.advent.twentyfour.{PuzzleSolution, PuzzleTest, Solver}
import com.guardian.advent.{AdventOfCodeParser, DecemberTwentyFive}

import scala.collection.mutable.{Map => MutableMap}
import scala.annotation.tailrec
import scala.collection.immutable.ArraySeq
import scala.util.Try

case class LightMachine(indicatorLights: Seq[Boolean], buttons: List[(List[Int], Int)], joltages: List[Int] ) {
  lazy val lightIndies = indicatorLights.zipWithIndex.filter { case (on, _) => on }.map { case (_, i) => i }.toSet
  lazy val buttonIndexes = buttons.map { case (_, index) => index }
  lazy val joltageIndexes = joltages.zipWithIndex.filter { case (joltage, _) => joltage > 0 && joltage % 2 == 1 }.map { case (_, i) => i }.toSet

  val evenJoltages = joltages.forall{ joltage => joltage % 2 == 0}

  val numButtons = buttons.size
  val indexedJoltages = joltages.zipWithIndex


  def buttonIterator(index: Int): Option[Iterator[Int]] = buttons.find{ case(_, buttonIndex) => index == buttonIndex }.map{ case(buttons, _) => buttons.iterator }

  def indicatorLightsByJoltage: LightMachine = copyReduced(this.joltages)

  def copyReduced(reducedJoltages: List[Int]): LightMachine = {
     val reducedIndidicatorLinghts = reducedJoltages.map{ light => light % 2 == 1}
     this.copy(indicatorLights = reducedIndidicatorLinghts)
  }

  def copyToEven: LightMachine =
    this.copy(
      indicatorLights = List.fill(indicatorLights.size)(true),
      joltages = joltages.map{ joltage => joltage - 1 }
    )
}

trait DecemberTenParser extends AdventOfCodeParser[LightMachine, List[LightMachine]] {

  override def lineParser(line: String): Option[LightMachine] = Try {

     line match {
        case s"[$lightsStr] $buttonsStr {$joltagesStr}" =>
          val indicatorLights = lightsStr.map{ ch => ch == '#' }.toSeq
          val buttons = buttonsStr.split(" ").toList
            .map{ s => s.stripPrefix("(").stripSuffix(")").trim.split(",").toList }
            .flatMap { sl =>  Try { sl.map(_.toInt) }.toOption}

          val joltages = joltagesStr.split(",").toList.flatMap{ s => Try{s.toInt}.toOption }
          LightMachine(indicatorLights, buttons.zipWithIndex, joltages)
    }
  }.toOption

  override def sequenceToCollection(seq: Seq[LightMachine]): List[LightMachine] = seq.toList
}

trait DecemberTen extends DecemberTwentyFive[Int, List[LightMachine], Int] with DecemberTenParser {

  override def day: Int = 10
  override def solver: Solver[Int, Int] = listTotalSolver(0)


  @tailrec
  final def iterateThroughPressGroups(lightMachine: LightMachine, buttonPresses: Int = 1, current: Iterator[List[Int]] = Iterator.empty): Int = {
    val (pressIterationTest, pressIterationGenerate)  = nextPressesIterator(lightMachine.buttonIndexes, current).duplicate
    val solved = tryButtonsForDepth(pressIterationTest, lightMachine)
    if(solved.isDefined)
      buttonPresses
    else iterateThroughPressGroups(lightMachine, buttonPresses + 1, pressIterationGenerate)
  }

  @tailrec
  final def tryButtonsForDepth(presses: Iterator[List[Int]], lightMachine: LightMachine): Option[List[Int]] = {
    if(presses.isEmpty) None
    else {
      val buttons = tryButtons(presses.next, lightMachine)
      if (buttons.isDefined) buttons else tryButtonsForDepth(presses, lightMachine)
    }
  }

  protected def nextPressesIterator(base: List[Int], current: Iterator[List[Int]] = Iterator.empty): Iterator[List[Int]] = {
    if(current.isEmpty) base.iterator.map { i => List(i) }
    else
      current.flatMap { curr => base.filter{ next => next != curr.last } map{ next => curr ::: List(next) } }
        .map{ buttonIndexes => buttonIndexes.toSet }
        .distinct
        .map(_.toList)
  }

  protected def nextPressesIteratorX(lightMachine: LightMachine): Iterator[List[Int]]  = {
    lightMachine.buttons.map{ case (buttons, _) => buttons }
      .toSet
      .subsets()
      .map (_.toList.flatten)
  }



  protected def tryButtons(next: List[Int], lightMachine: LightMachine): Option[List[Int]] = {
    val allLightsLit  =  next.flatMap{ lightIndex => lightMachine.buttons.find{ case(_, index) => lightIndex == index } }
        .flatMap{ case(lights, _) => lights }

     val oddPresses = allLightsLit
       .iterator
       .groupMapReduce(identity){ _ => 1 }{ case(a, b) => a + b }
       .filter{ case(_, pressed) => pressed % 2 == 1 }

    (oddPresses.keySet == lightMachine.lightIndies).toOption(allLightsLit)
  }

  protected def makePressMap(allLightsList: List[Int]): Map[Int, Int] = {
    allLightsList
      .groupMapReduce(identity){ _ => 1}{ case(a, b) => a + b }
  }


  def checkPressess(presses: Map[Int, Int], lightMachine: LightMachine): Boolean
}

trait DecemberTenPartOne extends DecemberTen {

  def rawSolution: List[Int] = rawInput.map { lightMachine => iterateThroughPressGroups(lightMachine) }
  /*override def rawSolution: List[Int] = rawInput.zipWithIndex.map { case (lightMachine, index) =>
    val g = iterateThroughPressGroups(lightMachine)
    println(s"Machine $index, oresses: $g")
    g
  }*/

  override def checkPressess(presses: Map[Int, Int], lightMachine: LightMachine): Boolean = presses.keySet == lightMachine.lightIndies
}

object DecemberTenPartOneTest extends DecemberTenPartOne with PuzzleTest with App
object DecemberTenPartOneSolution extends DecemberTenPartOne with PuzzleSolution with App

trait DecemberTenPartTwo extends DecemberTen {

  override def rawSolution: List[Int] = rawInput.zipWithIndex.map {
    case (lightMachine, index) =>
      val minPresses = minimumPressesForJoltage(lightMachine)
      println(s"Light machine $index presses $minPresses")
      minPresses
  }

  def minimumPressesForJoltage(lightMachine: LightMachine): Int = {

/*
    val pressesIterator = findAllPressGroupsForMachine(lightMachine.indicatorLightsByJoltage)
      .map {
        case (lightList, numberOfPresses) =>
          val (updatedJoltages, reductionCnt) = updateJoltages(lightList, lightMachine.joltages)
          (updatedJoltages, numberOfPresses, reductionCnt)
      }

    val (_, pressCount, reductionCnt) = {
      val next = pressesIterator.hasNext
      if(next) pressesIterator.minBy{ case (joltages, _, _) => joltages.sum }
      else {
        val reductionCount = simplifyUpdatedJoltages(lightMachine.joltages)._2
        (0, 0, reductionCount)
      }
    }
*/

    val (joltages, pressCount, reductionCnt) = findAllPressGroupsForMachine(lightMachine.indicatorLightsByJoltage)
      .map {
        case (lightList, numberOfPresses) =>
          val (updatedJoltages, reductionCnt) = updateJoltages(lightList, lightMachine.joltages)
          (updatedJoltages, numberOfPresses, reductionCnt)
      }
      .minBy{ case (joltages, _, _) => joltages.foldLeft(0) { case (a, b) => a + b } }

    val minPressesForReducedJoltage = iterateThroughPressGroups(lightMachine)
    minPressesForReducedJoltage * reductionCnt + pressCount
  }

  def findAllPressGroupsForMachine(lightMachine: LightMachine, buttonPresses: Int = 1, currentPressGroups: Iterator[List[Int]] = Iterator.empty, acc: List[(List[Int], Int)] = List.empty) : Iterator[(List[Int], Int)] = {
    if(buttonPresses > lightMachine.numButtons )
      acc.iterator
    else {

      val nextGenerationPresses  = nextPressesIterator(lightMachine.buttonIndexes, currentPressGroups).toList
      val seenPressGroups = acc.map{ case(pressGroup, _) => pressGroup }
      val nextMatchingPressGroups = nextGenerationPresses
        .flatMap{ press => tryButtons(press, lightMachine) }
        .filterNot{ pressGroup => seenPressGroups.contains(pressGroup) }
        .map{ pressMap => (pressMap, buttonPresses) }

      findAllPressGroupsForMachine(lightMachine, buttonPresses + 1, nextGenerationPresses.iterator, acc ++ nextMatchingPressGroups.iterator)
    }
  }

  protected def updateJoltages(lightList: List[Int], currentJoltages: List[Int], simplify: Boolean = true): (List[Int], Int) = {
    val indexedJoltageIncrements = makePressMap(lightList).toList.sortBy{ case(buttonIndex, _) => buttonIndex }
  //  println(s"Updating with $indexedJoltageIncrements")
    val updatedJoltages = currentJoltages.zipWithIndex.map { case(joltage, joltageIndex) =>
      indexedJoltageIncrements.find { case (lightIndex, _) => lightIndex == joltageIndex}
        .map { case(_, joltageIncrement) =>
          val maybeIncrement = joltage - joltageIncrement
          maybeIncrement
        }.getOrElse(joltage)
    }
    if (simplify) simplifyUpdatedJoltages(updatedJoltages)
    else (updatedJoltages, 2)
  }

  protected def simplifyUpdatedJoltages(joltages: List[Int], cnt: Int = 2): (List[Int], Int) = {
    if(joltages.exists { joltage => joltage % 2 == 1}) (joltages, cnt)
    else simplifyUpdatedJoltages( joltages.map{ joltage => joltage / 2}, cnt + 1)
  }

  override def checkPressess(presses: Map[Int, Int], lightMachine: LightMachine): Boolean = presses.keySet == lightMachine.joltageIndexes
}

object DecemberTenPartTwoTest extends DecemberTenPartTwo with PuzzleTest with App {
/*
    rawInput.zipWithIndex.foreach { case (lightMachine, i) =>
      val all = findAllPressGroupsForMachine(lightMachine)
      println(s"Machine $i: ${all.toList}")
    }
*/

  val lightMachine = rawInput(1)
  println(lightMachine)
  val(joltages, pressCount, reductionCnt) = findAllPressGroupsForMachine(lightMachine.indicatorLightsByJoltage).map {
     case (presses, pressCnt) =>
        println(s"Presses ${presses}: ($pressCnt)")
        println(s"Old Joltages: ${lightMachine.joltages}")
        val (updatedJoltages, cnt) = updateJoltages(presses, lightMachine.joltages)
        println(s"New Joltages: $updatedJoltages * ($cnt) + $pressCnt")
        println("---")
        (updatedJoltages, pressCnt, cnt)


  }.minBy{ case(reducedJoltages, _, _) => reducedJoltages.foldLeft(0){ case(a,b) => a + b } }

  val pressesForReducedJoltage = iterateThroughPressGroups(lightMachine)
  println(s"Raw presses for $pressesForReducedJoltage: ${pressesForReducedJoltage * reductionCnt + pressCount} ")


}

object DecemberTenPartTwoSolution extends DecemberTenPartTwo with PuzzleSolution with App {

  val lm = rawInput(11)

  import scala.collection.mutable.{Map => MutableMap}


}

