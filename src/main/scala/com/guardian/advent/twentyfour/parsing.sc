import com.guardian.advent.twentyfive.LightMachine

import scala.collection.immutable.ArraySeq
import scala.collection.mutable.{Map => MutableMap}

val lm = LightMachine(ArraySeq(true, true, true, true, false),List((List(0, 3, 4),0), (List(1, 2),1), (List(1, 2, 4),2)),List(148, 22, 22, 148, 160))

val zeroJoltages = lm.joltages.map{_ => 0}

def pressesForSet( buttons: Set[List[Int]] ): List[Int] = {
  buttons.foldLeft(zeroJoltages) {
    case (acc, button) => button.foldLeft(acc) { case (acc, i) => acc.updated(i, acc(i) + 1) }
  }
}

def parity(joltages: List[Int]): List[Boolean] = joltages.map{ i => !(i % 2 == 0) }

val groupedJoltages = lm.buttons.map{ case(b, _) => b }.toSet.subsets().toList
  .map { case b => pressesForSet(b) -> b.size }
  //.toSeq
  .groupBy{ case(joltages, _) => parity(joltages) }
  .withDefaultValue(List.empty)

val memo = MutableMap.empty[List[Int], Option[Int]]

def findMin(joltages: List[Int]): Option[Int] = {
   memo.getOrElseUpdate(joltages, {
     if(joltages == zeroJoltages) Some(0)
     else if (joltages.exists(_ < 0)) None
     else {
       (for {
         (pressJoltages, presses) <- groupedJoltages(parity(joltages))
         newJoltages = (joltages.lazyZip(pressJoltages)).map{ case(a, b) => a - b }.map{ a => a / 2}
         newPresses <- findMin(newJoltages)
       } yield 2 * newPresses + presses ).minOption
     }
   } )
}

val min = findMin(lm.joltages)