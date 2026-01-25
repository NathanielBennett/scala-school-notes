def nextPressesIterator(base: List[Int], current: Iterator[List[Int]] = Iterator.empty): Iterator[List[Int]] = {
  if(current.isEmpty) base.iterator.map { i => List(i) }
  else
    current.flatMap{ curr => base.filter{ next => next != curr.last } map{ next => curr ::: List(next) } }
      .map{ buttonIndexes => buttonIndexes.toSet }
      .distinct
      .map(_.toList)
}

val l = List(
  List(1,2,3).toSet,
  List(2,1,3).toSet,
  List(1,3,2).toSet,
).iterator.distinct.map(_.toList).toList

val base = List(1,2,3,4)

val (first, current) = nextPressesIterator(base).duplicate
first.size
val (second, newCurrentOne) = nextPressesIterator(base, current).duplicate
second.size
val (third, newCurrentTwo) = nextPressesIterator(base, newCurrentOne).duplicate
third.size
val (fourth, newCurrentThree) = nextPressesIterator(base, newCurrentTwo).duplicate
fourth.size
