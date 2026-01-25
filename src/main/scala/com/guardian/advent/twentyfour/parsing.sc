val l = List(1,2,3)

val start = l.iterator

val (base, next) = l.iterator.map{ i => Iterator(i) }.duplicate

val two = base
   .flatMap { o => l.map { i => (o ++ Iterator(i)) } }

two.foreach{
  it => println(it.toList)
}