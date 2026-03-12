val l = List(1,2,3,4)

val l2 = l.map{ i => !(i % 2 == 0) }
val l3 = l.map{ i => if (i % 2 != 0) true else false }