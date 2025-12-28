package com.guardian.advent.twentyfive

import com.guardian.advent.twentyfour.{PuzzleSolution, PuzzleTest, Solver}
import com.guardian.advent.{AdventOfCodeParser, DecemberTwentyFive}

import scala.annotation.tailrec
import scala.util.Try

trait DecemberEightParser extends AdventOfCodeParser[(Int, Int, Int), List[(Int, Int, Int)]] {

  override def sequenceToCollection(seq: Seq[(Int, Int, Int)]): List[(Int, Int, Int)] = seq.toList

  override def lineParser(line: String): Option[(Int, Int, Int)] = {
    val intList = line.split(",").toList.flatMap {
      intS => Try(intS.toInt).toOption
    }
    intList match {
      case List(a, b, c) => Some((a, b, c))
      case _ => None
    }
  }
}

trait DecemberEight extends DecemberTwentyFive[Int, List[(Int, Int, Int)], Int] with DecemberEightParser {

  type JunctionBox = (Int, Int, Int)
  type EuclideanLength = (JunctionBox, JunctionBox, Double)

  override def day: Int = 8

  override def solver: Solver[Int, Int] = new Solver[Int, Int] {
    override def solution(list: List[Int]): Int = list.foldLeft(1) {
      case(total, next) => total * next
    }
  }

  def addShortestConnectionsToCircuitsSet(euclideanLength: EuclideanLength,  circuits: List[Set[JunctionBox]], connectionCnt: Int = 1): (Int, List[Set[JunctionBox]]) = {
    if(circuits.isEmpty) (1, List(Set(euclideanLength._1, euclideanLength._2)))
    else {
      val (junctionBoxA, junctionBoxB, _) = euclideanLength
      val matchingCircuits = circuits.filter{ circuit => circuit.contains(junctionBoxA) || circuit.contains(junctionBoxB) }
        .filterNot{ circuit => circuit.contains(junctionBoxA) && circuit.contains(junctionBoxB) }
      lazy val containsBoth = circuits.exists { circuit => circuit.contains(junctionBoxA) && circuit.contains(junctionBoxB) }

      val (connectionsA, connectionsB) = matchingCircuits.partition{ circuit => circuit.contains(junctionBoxA) }
      val (unionedCircuits, newConnections) = (connectionsA.isEmpty, connectionsB.isEmpty) match {
        case (true, true) if containsBoth =>
          (List.empty, 1)
        case (true, true) => (List(Set(euclideanLength._1, euclideanLength._2)), 1)
        case (true, false) => (connectionsB.map( withB => withB + junctionBoxA), connectionsB.size)
        case (false, true) => (connectionsA.map( withA => withA + junctionBoxB), 1)
        case (false, false) =>
          val unions = (for{
            circuitWithBoxA <- connectionsA
            circuitWithBoxB <- connectionsB
          } yield circuitWithBoxA.union(circuitWithBoxB)  ).distinct
          (unions, unions.length)
        }
        (connectionCnt + newConnections, unionedCircuits ++ circuits.filterNot {circuit => matchingCircuits.contains(circuit) } )

    }
  }

  protected def orderedEuclideanDistances(junctionBoxes: List[JunctionBox], acc: List[EuclideanLength] = List.empty): List[EuclideanLength] = {
    junctionBoxes match {
      case Nil =>
        acc.sortBy{ case(_, _, distance) => distance }
      case head :: tail =>
        val next = euclideanDistancesForJunctionBox(head, tail)
        orderedEuclideanDistances(tail, next ::: acc)
    }
  }

  protected def euclideanDistancesForJunctionBox(junctionBox: JunctionBox, otherJunctionBoxes: List[JunctionBox], acc: List[EuclideanLength] = List.empty): List[EuclideanLength] = {
    otherJunctionBoxes match {
      case Nil => acc
      case head :: tail =>
        val next = euclideanDistance(junctionBox, head)
        euclideanDistancesForJunctionBox(junctionBox, tail, ( junctionBox, head, next) :: acc )
    }
  }

  private def euclideanDistance(junctionBoxA: JunctionBox, junctionBoxB: JunctionBox): Double = {
    val (xA, yA, zA) = junctionBoxA
    val (xB, yB, zB) = junctionBoxB

    val (squartDiffX, squartDiffY, squartDiffZ) = (
      Math.pow(xB - xA, 2),
      Math.pow(yB - yA, 2),
      Math.pow(zB - zA, 2)
    )
    Math.sqrt(squartDiffX + squartDiffY + squartDiffZ)
  }
}

trait DecemberEightPartOne extends DecemberEight {

  val connectionLimit: Int

  override def rawSolution: List[Int] = {

    val orderedEuclideans = orderedEuclideanDistances(rawInput)
    val circuits = makeShortestConnections(orderedEuclideans)
    circuits.map{ circuit => circuit.size }.sorted.reverse.take(3)
  }

  @tailrec
  final def makeShortestConnections(sortedEuclideanDistances: List[EuclideanLength], connectionCnt: Int = 1,  acc: List[Set[JunctionBox]] = List.empty): List[Set[JunctionBox]] = {

    if(connectionCnt == connectionLimit) {
//      val end = sortedEuclideanDistances.zipWithIndex.find { case ((a, b, _), index) => (a == (216,146,977) && b == (117, 168, 530)) || (b == (216,146,966) && a == (117, 168, 530))  }
      acc
    } else {
      val (nextConnectionCount, nextCircuits) = addShortestConnectionsToCircuitsSet(sortedEuclideanDistances.head, acc, connectionCnt)
      makeShortestConnections(sortedEuclideanDistances.tail, nextConnectionCount, nextCircuits)
    }
  }
}

object DecemberEightPartOneTest extends DecemberEightPartOne with PuzzleTest {
  override val connectionLimit: Int = 10
}
object DecemberEightPartOneSolution extends DecemberEightPartOne with PuzzleSolution {
  override val connectionLimit: Int = 1000
}

trait DecemberEightPartTwo extends DecemberEight {

  val targetCircuitSize = rawInput.size - 1

  override def rawSolution: List[Int] = {

    val orderedEuclideans = orderedEuclideanDistances(rawInput)
    findGodConnection(orderedEuclideans).map {
      case (junctionBoxA, junctionBoxB, _) =>
        List(junctionBoxA._1, junctionBoxB._1)
    }.getOrElse(List.empty)
  }


  @tailrec
  final def findGodConnection(sortedEuclideanDistances: List[EuclideanLength], acc: List[Set[JunctionBox]] = List.empty, unconnected: List[JunctionBox] = rawInput): Option[EuclideanLength] = {
    val head = sortedEuclideanDistances.head
    val nowUnconnected = unconnected.filterNot{ junctionBox => junctionBox == head._1 || junctionBox == head._2 }
    if(nowUnconnected.isEmpty && acc.size == 1 && acc.head.size == targetCircuitSize) Some(head)
    else {
      val (_, nextCircuits) = addShortestConnectionsToCircuitsSet(head, acc)
      findGodConnection(sortedEuclideanDistances.tail, nextCircuits, nowUnconnected)
    }
  }
}

object DecemberEightPartTwoTest extends DecemberEightPartTwo with PuzzleTest
object DecemberEightPartTwoSolution extends DecemberEightPartTwo with PuzzleSolution
