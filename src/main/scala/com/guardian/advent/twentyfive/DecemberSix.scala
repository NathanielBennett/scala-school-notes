package com.guardian.advent.twentyfive

import com.guardian.advent.{AdventOfCodeInstructionsParser, AdventOfCodeParser, DecemberTwentyFive}
import com.guardian.advent.parsers.{IntegerListParser, SingleLineListParser, StringParser}
import com.guardian.advent.twentyfour.{PuzzleSolution, PuzzleTest, Solver}

import scala.util.Try

trait DecemberSixParser extends AdventOfCodeInstructionsParser[String, List[String], (Char, Int), List[(Char, Int)]] {

  class StringParserImp(override val day: Int, override val test: Boolean) extends StringParser

  class OperatorStringParser(override val day: Int, override val test: Boolean) extends SingleLineListParser[(Char, Int)]  {
    override def lineToList(line: String): Option[List[(Char, Int)]] = {
      val indexedOperators = line.zipWithIndex.foldRight(List[(Char, Int)]()) {
        case (indexedOperator, acc) =>
          val (chr, index) = indexedOperator
          if (!chr.isWhitespace) (chr, index) :: acc
          else acc
      }
      Some(indexedOperators)
    }
  }

  override def splitRawInput(): (List[String], List[String]) = {
    val rawLines = getLines()
    (rawLines.take(rawLines.length-1), rawLines.takeRight(1) )
  }

  override def inputParser: AdventOfCodeParser[String, List[String]] = new StringParserImp(day, test)
  override def instructionParser: AdventOfCodeParser[(Char, Int), List[(Char, Int)]] = new OperatorStringParser(day, test)
}

trait DecemberSix extends DecemberTwentyFive[Long, (List[String], List[(Char, Int)]), Long] with DecemberSixParser {

  type Calculator = (Long, Int) => Long
  def multiply: Calculator
  def add: Calculator = (long, int) => long + int

  override def day: Int = 6
  override def solver: Solver[Long, Long] = listTotalSolver(0L)

  val (inputs, operators) = rawInput
  lazy val calculators: List[Calculator] = operators.flatMap {
    case(operator, _) => Try { operator match {
        case '+' => add
        case '*' => multiply
      }
    }.toOption
  }
}

trait DecemberSixPartOne extends DecemberSix {

  override def multiply: Calculator = (long, int) => long * int

  override def rawSolution: List[Long] = {
    val longInputs = for {
      line <- inputs
      ints = line.split(" ").toList.flatMap { s => Try {s.trim.toInt}.toOption }
    } yield ints

    tabulate(longInputs)
  }

  protected def tabulate(inputsToProcess: List[List[Int]], acc: List[(Long, Calculator)] = List.empty): List[Long] = {
    inputsToProcess match  {
      case Nil => acc.map{ case(total, _ ) => total }
      case head :: tail =>
        if(acc.isEmpty)
          tabulate(tail, head.map{ i => i.toLong }.zip(calculators) )
        else {
          val decoratedInputs = head.zip(acc)
          val nextAcc = decoratedInputs.map{
            case (next, (runningTotal, calculator)) => (calculator(runningTotal, next), calculator)
          }
          tabulate(tail, nextAcc)
        }
    }
  }
}

object DecemberSixPartOneTest extends DecemberSixPartOne with PuzzleTest
object DecemberSixPartOneSolution extends DecemberSixPartOne with PuzzleSolution

trait DecemberSixPartTwo extends DecemberSix {

  lazy val operatorIndexes = operators.map{ case(_, index) => index }

  override def multiply: Calculator = (long, int) => if(long == 0L) int.toLong else long * int

  override def rawSolution: List[Long] = {
    val rawTabulatedInputs = inputs.map{ input => rawInputToColumnStrings(input) }
    tabulate(rawTabulatedInputs)
  }

  private def rawInputToColumnStrings(rawColumns: String, colIndexes: List[Int] = operatorIndexes, acc: List[String] = List.empty): List[String] = {
     colIndexes match {
       case Nil => acc.reverse
       case head :: Nil => rawInputToColumnStrings( rawColumns, Nil, rawColumns.drop(head) :: acc )
       case head :: next :: tail => rawInputToColumnStrings(rawColumns, next :: tail, rawColumns.slice(head, next -1) :: acc )
     }
  }

  private def tabulate(rawInputs: List[List[String]], acc: List[List[String]] = List.empty ): List[Long] = {
    rawInputs match {
      case Nil => acc.zip(calculators).map{ case(intsAsStringList, calculator) => totalList(intsAsStringList, calculator) }
      case head :: tail =>
        val nextAcc = if(acc.isEmpty) initRunningTotals(head) else nextTabulation(head, acc)
        tabulate(tail, nextAcc)
    }
  }

  private def totalList(tabularList: List[String], calculator: Calculator): Long = {
    val tabularListInts = tabularList.flatMap{ numberString =>
      Try{ numberString.removeAllWhiteSpace.toInt }.toOption
    }

    tabularListInts.foldLeft(0L) {
      case(runningTotal, next) => calculator(runningTotal, next)
    }
  }

  private def initRunningTotals(initialTotals: List[String]): List[List[String]] = {
    for {
      initialTotal <- initialTotals
      initialTabulatedTotals = initialTotal.flatMap{ ch => List(s"$ch") }.toList
    } yield initialTabulatedTotals
  }

  private def nextTabulation(nextValues: List[String], currentAcc: List[List[String]]): List[List[String]] = {

    val nextValuesZippedWithCurrent = nextValues.zipWithIndex.flatMap {
      case(nextValue, nextValueIndex) =>
        Try { currentAcc(nextValueIndex) }
          .map { currentAccRow => (currentAccRow, nextValue.zipWithIndex.toList ) }.toOption
    }

    nextValuesZippedWithCurrent.map { case(current, next) =>
      next.map{ case(nextValue, nextIndex) =>
        Try { current(nextIndex) }.toOption.map { currentValue =>
          if (currentValue.isNotWhiteSpace) s"$currentValue$nextValue" else s"$nextValue"
        }.getOrElse(s"$nextValue")
      }
    }
  }
}

object DecemberSixPartTwoTest extends DecemberSixPartTwo with PuzzleTest
object DecemberSixPartTwoSolution extends DecemberSixPartTwo with PuzzleSolution