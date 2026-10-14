package com.guardian

import java.time.LocalDate
import java.time.format.DateTimeFormatter
import scala.io.Source
import scala.util.Try

object JoinGrouper extends App {

  val startDate = LocalDate.of(2024, 12, 31)
  val formatter = DateTimeFormatter.ofPattern("yyyy/MM/dd")

  val rawLines = Source.fromFile(s"${System.getProperty("user.home")}/Downloads/latest.csv").getLines().toList.tail

  rawLines.flatMap { line =>
    Try {
      val splitLine = line.split(",").toList
      splitLine(2)
      (LocalDate.parse(splitLine(2), formatter), line)
    }.toOption
  }.filter{ case (joinedDate, _) => joinedDate.isAfter(startDate) }
   .groupBy { case (joinedDate, _) => (joinedDate.getYear, joinedDate.getMonth) }
    .toList
    .sortBy{case(yearMonth, _) => yearMonth}
    .foreach {
      case( (year, month), members) =>
        println(s"${month.toString} $year: ${members.size}")
    }
}
