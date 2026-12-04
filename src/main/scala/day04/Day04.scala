package day04

import scala.io.Source
import scala.util.boundary

val source = Source.fromResource("day04.in")
val input: Seq[Seq[Colour]] = source.getLines().map(_.toSeq).toSeq

type Colour = Char
object Colour {
    val UNKNOWN = '?'
    val RED = 'r'
    val ORANGE = 'o'
    val YELLOW = 'y'
    val GREEN = 'g'
    val BLUE = 'b'
    val VIOLET = 'v'
}
import Colour.*

object NoMatch

def matchColour(colour1: Colour, colour2: Colour): Colour | NoMatch.type =
    if colour1 == UNKNOWN then
        colour2
    else if colour2 == UNKNOWN then
        colour1
    else if colour1 == colour2 then
        colour1
    else
        NoMatch

def matchColours(colours1: Seq[Colour], colours2: Seq[Colour]): Seq[Colour] | NoMatch.type = {
    val matches: Seq[Colour | NoMatch.type] = colours1.lazyZip(colours2).map(matchColour)
    if matches.contains(NoMatch) then
        NoMatch
    else
        matches.asInstanceOf[Seq[Colour]]
}

def subsequences[T](line: Seq[T], size: Int): Seq[Seq[T]] =
    LazyList.from(line.grouped(size))

def isSubsequencesMatch(subsequences: Seq[Seq[Colour]]): Boolean = {
    if subsequences.length == 1 then return true

    val iterator = subsequences.iterator
    var sequence: Seq[Colour] = iterator.next()

    while iterator.hasNext do
        val next = iterator.next()
        matchColours(next, sequence) match
            case colours: Seq[Colour] => sequence = colours
            case NoMatch => return false

    true
}

def requiredInstructions(line: Seq[Colour]): Int =
    Range.inclusive(1, line.size).find(subsize => isSubsequencesMatch(subsequences(line, subsize))).get

def solve1(input: Seq[Seq[Colour]]): Int =
    input.map(requiredInstructions).sum

def solve2(input: Seq[Seq[Colour]]): Int =
    requiredInstructions(input.flatten)

@main def main(): Unit = {

    val result1 = solve1(input)
    println(result1)

    val result2 = solve2(input)
    println(result2)

}


// Testing code

@main def test(): Unit = {

    println(requiredInstructions("rgbrgbrgbr"))
    println(requiredInstructions("?rv"))
    println(requiredInstructions("o??v???y"))
    println(requiredInstructions("??bg?v??"))
    println(requiredInstructions("??b?????"))
    println(requiredInstructions("???"))

}
