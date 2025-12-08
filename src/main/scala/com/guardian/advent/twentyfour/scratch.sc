import scala.util.Try

/*
val l = List("123", "328", " 51", "64")

val l2 = List("  6", "98 ", "215", "314")

val d3 = l.map {
  s => s.flatMap {ch => List(s"$ch") }.toList
}

val d4 = (for {
  rawString <- l
  s = rawString.flatMap {ch => List(s"$ch") }.toList
} yield s)
*/

implicit class RichString(s: String) {
  def isAllWhitespace: Boolean = s.toList.forall( c => c.isWhitespace )
  def isNotWhiteSpace: Boolean = s.toList.find{ ch => !ch.isWhitespace }.isDefined
}

def initTotals( rawStrings: List[String] ): List[List[String]] =
  for {
    rawString <- rawStrings
    tabulatedHeads = rawString.flatMap{ ch => List(s"$ch") }.toList
  } yield tabulatedHeads

def nextTabulation(nextValues: List[String], currrentAcc: List[List[String]]): List[List[String]] = {
  val nextValuesZippedWithCurrent = nextValues.zipWithIndex.flatMap {
    case (nextValue, nextValueIndex) =>
      Try { currrentAcc(nextValueIndex) }
        .map { accRow => (accRow, nextValue.zipWithIndex.toList)}.toOption
  }

  nextValuesZippedWithCurrent.map {
    case(current, next) =>
      next.map { case(nextValue, nextValueIndex) =>
        Try (current(nextValueIndex)).toOption
          .map{ currentValue =>
            if(currentValue.isNotWhiteSpace) s"$currentValue$nextValue" else s"$nextValue"
          }.getOrElse(s"$nextValue")
      }
  }
}

def tabulate(rawInput: List[List[String]], acc: List[List[String]] = List.empty): List[List[String]] = {
  rawInput match {
    case Nil => acc
    case head :: tail =>
      val nextAcc = if (acc.isEmpty) initTotals(head) else nextTabulation(head, acc)
      tabulate(tail, nextAcc)
  }
}

val testInput = List(
    List("123", "328", " 51", "64"),
    List(" 45", "64 ", "387", "23"),
    List("  6", "98 ", "215", "314")
)

val tabulated = tabulate(testInput)



/*
d3.head
d3(1)
d3(2)
d3(3)
val zipped = l2.zipWithIndex.flatMap {
  case (next, index) => Try {
    d3(index)
  }.map { accRow => (accRow, next.zipWithIndex.toList) }.toOption
}

val f = zipped. map {
  case (acc, next) =>
    next.map {
      case (nextDigit, nextIndex) =>
        Try{acc(nextIndex)}.toOption.map {
          currentValue =>
            if(!currentValue.forall(c => c.isWhitespace)) s"$currentValue$nextDigit" else s"$nextDigit"
        }.getOrElse(s"$nextDigit")
    }
}
*/





