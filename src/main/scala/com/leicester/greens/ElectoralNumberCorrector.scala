package com.leicester.greens

import java.nio.file.{Files, Paths}
import scala.io.Source
import scala.jdk.CollectionConverters._
import scala.util.Try

case class RawElector(rawElectoralNumber: Int, rawElectorData: List[String]) {
  lazy val isMultiHouse: Boolean = rawElectorData.headOption.exists(_.contains("/"))

  private def isSequentiallyCorrect(numberOfPreviousElector: Int): Boolean =
    rawElectoralNumber > numberOfPreviousElector && (rawElectoralNumber - numberOfPreviousElector) < 3

  private def correctRollNumber(numberOfPreviousElector: Int): (Int, String) = {
    rawElectorData.headOption.map { rawRoleNumber =>
      splitRawRoleNumber(rawRoleNumber) match {
        case Right((_, resident)) => (numberOfPreviousElector, s"$numberOfPreviousElector/$resident")
        case Left(_) =>
          val updated = if(isSequentiallyCorrect(numberOfPreviousElector)) rawElectoralNumber else numberOfPreviousElector + 1
          (updated, updated.toString)
      }
    }.getOrElse(numberOfPreviousElector, numberOfPreviousElector.toString)
  }

  private def splitRawRoleNumber(rawRoleNumber: String): Either[String, (String, String)] = {

    val index = rawRoleNumber.indexOf("/")
    if(index > 0) Right((rawRoleNumber.take(index), rawRoleNumber.substring(index + 1)))
    else Left(rawRoleNumber)
  }

  def updateWithCorrectedRollNumber(numberOfPreviousElector: Int): RawElector = {
    val (correctedRollNumber, correctedRollNumberString) = correctRollNumber(numberOfPreviousElector)
    RawElector(correctedRollNumber, correctedRollNumberString :: rawElectorData.tail)
  }
}

object ElectoralNumberCorrector extends App {

  val regPath = s"${System.getProperty("user.home")}/marked/south/stoneygate/2023/stb-1-1.csv"

  val lines = Source.fromFile(regPath).getLines().toList

  def replaceElectoralRoleNo(rawRoleNo: String, currentRowNumber: Int): Int = {
    if(rawRoleNo.contains("/")) {
      Integer.parseInt(rawRoleNo.takeWhile{c => c.isDigit}) + 1
    } else currentRowNumber + 1
  }

  def rewriteRoleNumbers(rawElectors: List[RawElector], maybeLastElector: Option[RawElector] = None, acc: List[String] = List.empty): List[String] = {

    rawElectors match {
      case Nil => acc.reverse
      case head :: tail =>
        val clean = maybeLastElector.map {
          lastElector => head.updateWithCorrectedRollNumber(lastElector.rawElectoralNumber)
        }.getOrElse(head)
        rewriteRoleNumbers(tail, Some(clean), clean.rawElectorData.mkString(",") :: acc)
    }
  }

  val rawElectors = lines.flatMap { rawElector =>
    Try {
      val splitLane = rawElector.split(",").toList
      RawElector(splitLane(0).takeWhile{ c => c.isDigit}.toInt, splitLane)
    }.toOption
  }

  println(s"Raw Records ${lines.size}")
  println(s"With Role Numbers ${rawElectors.size}")
  println(lines.take(2))
  println(rawElectors.headOption)

  val cleanElectors = rewriteRoleNumbers(rawElectors)
  (0 to rawElectors.size).foreach {
    index =>
      println(rawElectors(index).rawElectorData.mkString(","))
      println(cleanElectors(index))
      println("++++")
  }
  /*
    Files.write(Paths.get(regPath), cleanElectors.asJava)
  */
}
