package com.guardian.advent.twentyfive

import com.guardian.advent.twentyfive.DecemberTenPartTwoSolution.zeroJoltages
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

  val numButtons = buttons.size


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
    if(solved.isDefined) {
      println(s"Presses $buttonPresses")
      buttonPresses
    } else iterateThroughPressGroups(lightMachine, buttonPresses + 1, pressIterationGenerate)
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

    val x = (oddPresses.keySet == lightMachine.lightIndies).toOption(allLightsLit)
    x.foreach { to => println(s"Result $to") }
    x
  }

  protected def makePressMap(allLightsList: List[Int]): Map[Int, Int] = {
    allLightsList
      .groupMapReduce(identity){ _ => 1}{ case(a, b) => a + b }
  }

  protected def pressesGroupsForMachine(lightMachine: LightMachine): Iterator[(List[Int], Int)] = {
    //TODO refactor out index from machine
    val l = lightMachine.buttons.map{ case(button, _) => button }
      .toSet
      .subsets()
      l.map { buttonSet => (buttonSet.toList.flatten, buttonSet.size) }
  }

  def checkPressess(presses: Map[Int, Int], lightMachine: LightMachine): Boolean
}

trait DecemberTenPartOne extends DecemberTen {

  override def checkPressess(presses: Map[Int, Int], lightMachine: LightMachine): Boolean = presses.keySet == lightMachine.lightIndies

  override def rawSolution: List[Int] = {
    rawInput.flatMap {
      case lightMachine =>
        val pressGroup = pressesGroupsForMachine(lightMachine)
        fewestPressesForMachine(pressGroup, lightMachine.indicatorLights)
    }
  }

  @tailrec
  final def fewestPressesForMachine(pressIterator: Iterator[(List[Int], Int)], lights: Seq[Boolean]) : Option[Int] = {
    if (pressIterator.isEmpty) None
    else {
      val (nextPressGroup, count) = pressIterator.next()
      val lightsForPressGroup = pressCountsToLights(nextPressGroup, lights.size)
      if ( lightsForPressGroup == lights ) Some(count) else fewestPressesForMachine(pressIterator, lights)
    }
  }

  def pressCountsToLights(allLightsForPresses: List[Int], targetSize: Int): Seq[Boolean] = {
    val pressIterator = allLightsForPresses.iterator
      .groupMapReduce(identity){ _ => 1}{ case(a, b) => a + b }
      .toSeq
      .sortBy{ case (lightIndex, _) => lightIndex }

    (0 until targetSize).toSeq.map {
      targetIndex =>
        pressIterator.find{ case(lightIndex, _) => lightIndex == targetIndex }
          .map{ case(_, switchCount) => !(switchCount % 2 == 0) }.getOrElse(false)

    }
  }
}

object DecemberTenPartOneTest extends DecemberTenPartOne with PuzzleTest
object DecemberTenPartOneSolution extends DecemberTenPartOne with PuzzleSolution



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

  //11 = 170
  val lm = rawInput(1)

  import scala.collection.mutable.{Map => MutableMap}

  val zeroJoltages = lm.joltages.map{_ => 0}

  def pressesForSet(allLightsForPresses: List[Int], targetSize: Int): List[Int] = {
     val pressIterator = allLightsForPresses.iterator
       .groupMapReduce(identity){ _ => 1 }{ case(a, b) => a + b }
       .toSeq
       .sortBy{ case(lightIndex, _) => lightIndex }

    (0 until targetSize).map {
      targetIndex =>
        pressIterator.find{ case(lightIndex, _) => lightIndex == targetIndex }
          .map{ case(_, switchCount) => switchCount }
          .getOrElse(0)
    }.toList
  }

  def parity(joltages: List[Int]): List[Boolean] = joltages.map{ i => !(i % 2 == 0) }

  val groupedJoltagesMe: Map[List[Boolean], List[(List[Int], Int)]] = pressesGroupsForMachine(lm)
    .map { case(presses, pressCnt) =>
      val pressTotals = pressesForSet(presses, lm.joltages.size)
       pressTotals -> pressCnt
    }
    .toList
    .groupBy{ case(joltages, _) => parity(joltages) }
    .withDefaultValue(List.empty)


  val memo = MutableMap.empty[List[Int], Option[Int]]


  def findMin(joltages: List[Int], cnt: Int = 0, index: Int = -1): Option[Int] = {
    //println(s"Joltages($cnt): Joltages: $joltages")

    memo.getOrElseUpdate(joltages, {
    //  println(s"Get: $cnt")
      if(joltages == zeroJoltages){
        println(s"None $cnt, $index")
        Some(0)
      }
      else if (joltages.exists(_ < 0)) None
      else {
        val joltagePresses = groupedJoltagesMe(parity(joltages))
     //   println(s"($cnt) JoltPressess: ${joltagePresses}(${joltagePresses.size}) ")
        val x = ( for {
          ((pressJoltages, presses), pressIndex) <- joltagePresses.zipWithIndex
          newJoltages = (joltages.zip(pressJoltages)).map {
            case(a, b) =>
              val c = a - b
              c / 2
          }
          newPresses <- findMin(newJoltages, cnt + 1, pressIndex)
        } yield {
          val tot = 2 * newPresses + presses
          if(cnt == 4 && index == 0) {
            println(s"($cnt) JoltPressess: ${joltagePresses}(${joltagePresses.size}) ")
            println(s"Yield($cnt, $index) Press Joltages: $pressJoltages New Joltages: $newJoltages Presses: $presses newPresses: $newPresses: Total: $tot")
          }
          tot
        } )
       // println(s"x ($cnt, $index): $x")
        x.minOption
      }
    } )
  }


  def findMinMine(joltages: List[Int], currentPresses: Int = 0, cnt: Int = 0): Option[Int] = {

    val parities = parity(joltages)
    val gr = groupedJoltagesMe(parities)
    println(s"Size = ${gr.size}")
    val (newJoltages, pressJoltages, presses) = gr.headOption.map {
      case (pressJoltages, presses) =>
        val newJoltages = joltages.zip(pressJoltages).map { case (joltage, pressJoltage) =>
          (joltage - pressJoltage) / 2
        }
        (newJoltages, pressJoltages, presses)
    }.getOrElse(zeroJoltages, zeroJoltages, 0)
    val nextPresses = 2 * presses + currentPresses
    println(s"($cnt):: Press joltages: $pressJoltages, new joltages: $newJoltages, presses: $presses, nextPresses: $nextPresses ")
    if (newJoltages == zeroJoltages || cnt > 20) Some(nextPresses)
    else findMinMine(newJoltages, currentPresses + nextPresses, cnt + 1)
  }

  def findMinMineListTwo(joltages: List[Int], currentPresses: Int = 0, checkNext: List[(List[Int], Int)] = List.empty, cnt: Int = 0): Option[Int] = {

    println(s"Current: $currentPresses")

    val parities = parity(joltages)
    val grouped = groupedJoltagesMe(parities)

    val nextJoltagesAndPresses = grouped.flatMap {
      case (pressJoltages, presses) =>
        val newJoltages = joltages.zip(pressJoltages).map { case (joltage, pressJoltage) =>
          (joltage - pressJoltage) / 2
        }
        if (newJoltages.exists { joltage => joltage < 0 }) None
        else {
          val nextPresses = 2 * presses + currentPresses
          Some((newJoltages, pressJoltages, nextPresses))
        }
    }


    nextJoltagesAndPresses match {
      case Nil => checkNext match {
        case Nil => None
        case head :: tail =>
          val (nextJoltages, nextPresses) = head
          findMinMineListTwo(nextJoltages, nextPresses, tail)
      }
      case next if next.exists { case (joltages, _, _) => joltages == zeroJoltages } =>
        next.map { case (_, _, presses) => presses }.minOption
        case next =>
        val sorted = next.sortBy { case (_, _, presses) => presses }
        val (nextJoltages, _, nextPresses) = sorted.head
        findMinMineListTwo(nextJoltages, currentPresses + nextPresses, sorted.tail.map { case (joltages, _, presses) => (joltages, currentPresses + presses) } ::: checkNext )
    }
  }
  val min = findMin(lm.joltages)
  //val min2 = findMinMine(lm.joltages)
//  val min3 = findMinMineList(List((lm.joltages, 0)))
  val min4 = findMinMineListTwo(lm.joltages, 0)
  println(s"Other min $min")
  //println(s"Other min $min2")
 // println(s"Other min $min3")
  println(s"Other min: $min4")


/*
  val myMin = findMinMine(lm.joltages)
  println(s"Min $myMin")
*/


}

object DecemberTenPartTwoDebugger extends DecemberTenPartTwo with PuzzleSolution with App {

  val lightMachine = rawInput(11)

  val zeroJoltages = lightMachine.joltages.map{_ => 0}

  def pressesForSet( buttons: List[List[Int]] ): List[Int] = {
    buttons.foldLeft(zeroJoltages) {
      case (acc, button) => button.foldLeft(acc) {
        case (acc, i) => acc.updated(i, acc(i) + 1)
      }
    }
  }


  val button = lightMachine.buttons.map{ case(b, _) => b }
  println(s"Light machine: $lightMachine")
  val buttonToSet = button.toSet
  val buttonSubSets = button.toSet.subsets().map{ butt => butt.toList }.toList


  println(s"Button $button")
  println(s"ButtonsSet $buttonToSet")
  println(s"ButtonsSubSets $buttonSubSets")
  buttonSubSets.foreach{ but => println(s"Subset: $but(${but.size})")}
  println("+++++")
  val pressesPerSet = buttonSubSets.map{ case b =>
    println("xx")
      pressesForSet(b) -> b.size
  }.sortBy{ case (_, presses) => presses }
  println(s"Presses for set: $pressesPerSet")
  pressesPerSet.foreach { case(presses, nPresses) => println(s"presses: $presses, cnt $nPresses") }

  val groupedJoltages = pressesPerSet.groupBy{ case(joltages, _) => DecemberTenPartTwoSolution.parity(joltages) }
  groupedJoltages.foreach{ case(lights, pressed) => println(s"Lights: $lights, presses: $pressed") }
  println(s"Grouped $groupedJoltages")
}

object DecemberTenPartTwoDebuggerTwo extends DecemberTen with PuzzleSolution with App {

  def pressesForSetMe(allLightsForPresses: List[Int], targetSize: Int): List[Int] = {
    val pressIterator = allLightsForPresses.iterator
      .groupMapReduce(identity){ _ => 1}{ case(a, b) => a + b}
      .toSeq
      .sortBy{ case(lightIndex, _) => lightIndex }

    (0 until targetSize).map {
      targetIndex =>
        pressIterator.find{ case(lightIndex, _) => lightIndex == targetIndex }
          .map{ case(_, switchCount) => switchCount }
          .getOrElse(0)
    }.toList
  }

  def parity(joltages: List[Int]): List[Boolean] = joltages.map{ i => !(i % 2 == 0) }

  //Iterator[Set[List[Int


  def groupJoltages(lm: LightMachine): Map[List[Boolean], List[(List[Int], Int)]] = {
    pressesGroupsForMachine(lm)
      .map { case (presses, pressCnt) =>
        val pressTotals = pressesForSetMe(presses, lm.joltages.size)
        pressTotals -> pressCnt
      }
      .toList
      .groupBy { case (joltages, _) => parity(joltages) }
      .withDefaultValue(List.empty)
  }

  override def checkPressess(presses: Map[Int, Int], lightMachine: LightMachine): Boolean = ???

  override def rawSolution: List[Int] = ???

  println("Maybe")
  val groupedJoltages = rawInput.zipWithIndex.map { case(lm, index) => (groupJoltages(lm), index) }
  val (multiple, single) = groupedJoltages.partition { case (pressCounts, index) =>
    pressCounts.exists { case (a, b) => b.size > 1 }
  }
  println(s"Multiple ${multiple.size}")
  println(s"Single ${single.size}")
}


