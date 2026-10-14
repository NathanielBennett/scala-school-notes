package com.guardian

import java.nio.file.{FileSystems, Files, Paths, StandardCopyOption}
import scala.jdk.CollectionConverters._

object RawRenamer extends App {
   val constituencies = List("East", "South", "West")


   val rawDir = FileSystems.getDefault.getPath(s"${System.getProperty("user.home")}/marked/south/raw")
   val directories = Files.walk(rawDir).iterator().asScala.toList
     .filter { path => path.toFile.isDirectory && !path.toString.endsWith("raw") }
     .foreach {
       directoryPath =>

/*
                  val target = FileSystems.getDefault.getPath(directoryPath.getParent.toString, s"${directoryPath.getFileName.toString.replace(" ", "_").replace("&","and").toLowerCase}")
                  println(s"Moving $directoryPath to $target")

                  println(s"Dir: ${directoryPath.toString} ${directoryPath.getFileName}")
                  Files.move(
                    directoryPath,
                    target,
                    StandardCopyOption.REPLACE_EXISTING)
*/


              val wardDir = FileSystems.getDefault.getPath(directoryPath.toString)
              val groupedFles = Files.list(wardDir).iterator().asScala.toList
                .groupBy{ path => path.toString.split("/").last.take(3) }
                .foreach {
                   case(pollingDistrict, paths) =>
                    println(s"polling distring $pollingDistrict")
                    paths.zipWithIndex.foreach { case(path, index) =>
                      val target = FileSystems.getDefault.getPath(path.getParent.toString, s"${path.getFileName.toString.take(3)}-${index+1}.pdf")
                      println(s"Moving $path to $target")
                      Files.move(
                       path,
                       target,
                       StandardCopyOption.REPLACE_EXISTING)
                    }
                }
          }

}
