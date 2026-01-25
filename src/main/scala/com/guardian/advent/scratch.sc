import scala.util.Try

def nextPressesIteratorTwo(base: List[Int], depth: Int = 1, current: Iterator[Iterator[Int]] = Iterator.empty): Iterator[Iterator[Int]] = {
  if(depth == 1) base.iterator.map { i => Iterator(i) }
  else current.map{ currPessIndexes => currPessIndexes.toList}.toList
    .flatMap {
      currentPresses => base.filter{ next => !currentPresses.lastOption.contains(next) }
        .map{ i => (currentPresses ::: List(i)).iterator}
    }.iterator
}

def nextPressesIterator(base: List[Int], depth: Int = 1, current: Iterator[List[Int]] = Iterator.empty): Iterator[List[Int]] = {
  if(depth == 1) base.iterator.map { i => List(i) }
  else current.flatMap{ curr => base/*.filter{ next => !curr.lastOption.contains(next) }*/.map{ next => curr ::: List(next) } }
}

val base = (1 to 10).toList
val a = nextPressesIteratorTwo(base)
val b = nextPressesIteratorTwo(base, 2, a)
val c = nextPressesIteratorTwo(base, 3, b)
c.map(_.toList).toList



//a.map(_.toList).toList

/*
val b = nextPressesInteratorTwo(base, 2, a)
b.map(_.toList).toList
*/
