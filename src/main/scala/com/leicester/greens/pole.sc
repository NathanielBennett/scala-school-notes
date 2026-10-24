import scala.util.Try

val l = List("one", "two", "three")

Try(l(4)).toOption.isDefined
