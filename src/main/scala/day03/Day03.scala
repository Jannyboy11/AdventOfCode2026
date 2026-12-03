package day03

import scala.annotation.switch
import scala.io.Source
import day03.Cell.*

val source = Source.fromResource("day03.in")
val input: Forest = source.getLines().map(_.map(toCell)).toIndexedSeq

type Forest = IndexedSeq[IndexedSeq[Cell]]
enum Cell:
    case Empty
    case Tree

def toCell(char: Char): Cell = (char: @switch) match
    case '.' => Empty
    case '#' => Tree

def isTree(forest: Forest, x: Int, y: Int): Boolean = forest(y)(x) == Tree

def isSquare(forest: Forest, topLeftX: Int, topLeftY: Int, delta: Int): Boolean =
    isTree(forest, topLeftX, topLeftY) &&
        isTree(forest, topLeftX + delta, topLeftY) &&
        isTree(forest, topLeftX, topLeftY + delta) &&
        isTree(forest, topLeftX + delta, topLeftY + delta)

def countSquares(forest: Forest, delta: Int): Int = {
    var sum = 0
    for (y <- 0 until forest.size - delta) {
        for (x <- 0 until forest.head.size - delta) {
            if (isSquare(forest, x, y, delta)) {
                sum += 1
            }
        }
    }
    sum
}

def solve1(forest: Forest): Int = {
    var sum = 0
    for (delta <- 1 until Math.min(forest.size, forest.head.size)) {
        sum += countSquares(forest, delta)
    }
    sum
}

def isSquareRotated(forest: Forest, topLeftX: Int, topLeftY: Int, delta: Int, rotation: Int): Boolean = {
    assert(0 <= rotation && rotation < delta)
    assert(0 <= delta && delta < forest.size && delta < forest.head.size)

    val (x1, y1) = (topLeftX + rotation, topLeftY)                           // top left corner
    val (x2, y2) = (topLeftX + delta, topLeftY + rotation)                   // top right corner
    val (x3, y3) = (topLeftX, topLeftY + delta - rotation)                   // bottom left corner
    val (x4, y4) = (topLeftX + delta - rotation, topLeftY + delta)           // bottom right corner

    isTree(forest, x1, y1) &&
        isTree(forest, x2, y2) &&
        isTree(forest, x3, y3) &&
        isTree(forest, x4, y4)
}

def countSquares2(forest: Forest, delta: Int): Int = {
    var sum = 0
    for (y <- 0 until forest.size - delta ) {
        for (x <- 0 until forest.head.size - delta) {
            for (rotation <- 0 until delta) {
                if (isSquareRotated(forest, x, y, delta, rotation)) {
                    sum += 1
                }
            }
        }
    }
    sum
}

def solve2(forest: Forest): Int = {
    var sum = 0
    for (delta <- 1 until Math.min(forest.size, forest.head.size)) {
        sum += countSquares2(forest, delta)
    }
    sum
}

@main def main(): Unit = {

    val result1 = solve1(input)
    println(result1)

    val result2 = solve2(input)
    println(result2)

}


// Testing code

@main def test2(): Unit = {
    def stringToForest(string: String): Forest =
        string.linesIterator.map(_.map(toCell)).toIndexedSeq

    val exampleForest0 = stringToForest(
        """#...#
          |.....
          |.....
          |.....
          |#...#
          |""".stripMargin)
    val exampleForest1 = stringToForest(
        """.#...
          |....#
          |.....
          |#....
          |...#.
          |""".stripMargin)
    val exampleForest2 = stringToForest(
        """..#..
          |.....
          |#...#
          |.....
          |..#..
          |""".stripMargin)
    val exampleForest3 = stringToForest(
        """....#..
          |.......
          |#......
          |.......
          |......#
          |.......
          |..#....
          |""".stripMargin)

    val forests: Seq[Forest] = Seq(exampleForest0, exampleForest1, exampleForest2, exampleForest3)

    for (forest <- forests) {
        println(solve2(forest))
    }
}
