package day01

import scala.io.Source
import scala.collection.immutable.IntMap

val source = Source.fromResource("day01.in")
val input: Seq[Int] = source.getLines().map(_.toInt).toSeq

def solve(input: Seq[Int])(using ordering: Ordering[Int]): Int = {
    val counts = input.groupMapReduce(identity)(_ => 1)(_ + _)

    LazyList.from(counts.keys)
        .sortBy(counts)(using ordering)
        .take(3)
        .product
}

@main def main(): Unit = {

    val result1 = solve(input)(using Ordering[Int].reverse)
    println(result1)

    val result2 = solve(input)
    println(result2)

}