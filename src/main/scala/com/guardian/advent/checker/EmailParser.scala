package com.guardian.advent.checker


import java.io.{BufferedWriter, File, FileWriter}
import java.time.LocalDate
import java.time.format.DateTimeFormatter
import scala.io.Source
import scala.util.Try

object EmailParser extends App {


  val lines = Source.fromFile(s"${System.getProperty("user.home")}/Downloads/current.csv").getLines.toList

  println(lines(3))
  val emails = lines.tail.flatMap {
    record =>
        val fields = record.split(",")
      (for {
        surname <- Try(fields(0))
        firstName <- Try(fields(1))
        email <- Try(fields(5))
        } yield (surname, firstName, email)).toOption
  }

  println(s"Lewis people ${emails.filter{ case(surname, _, _) => surname.trim == "Lewis" }}")
  println(s"People called molly: ${emails.filter{ case(_, firstName, _) => firstName.trim.equalsIgnoreCase("Molly") }}  ")

}
