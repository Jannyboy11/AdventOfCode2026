package day02

import day02.Colour.*

import scala.annotation.switch
import scala.io.Source

val source = Source.fromResource("day02.in")
val input: IndexedSeq[Colour] = source.getLines().next().map(toColour)

def toColour(char: Char): Colour = (char: @switch) match {
    case 'r' => RED
    case 'o' => ORANGE
    case 'y' => YELLOW
    case 'g' => GREEN
    case 'b' => BLUE
    case 'v' => VIOLET
}

enum Colour {
    case RED, ORANGE, YELLOW, GREEN, BLUE, VIOLET
}

type RobotState = (position: Int, colour: Colour)

def step(state: RobotState, instruction: Colour): RobotState = {
    var step = (instruction.ordinal - state.colour.ordinal + 6) % 6
    if step == 0 then step = 6
    val newPos = state.position + step
    val newColour = Colour.fromOrdinal(newPos % 6)
    (newPos, newColour)
}

def solve1(program: IndexedSeq[Colour]): Int =
    program.foldLeft((position = 0, colour = RED))(step).position

def solve2(program: IndexedSeq[Colour]): Int =
    // order: RED, VIOLET, BLUE, GREEN, YELLOW, ORAGE
    val ordering: Ordering[Colour] = scala.math.Ordering.by((colour: Colour) => (colour.ordinal + 6 - 1) % 6).reverse
    val sortedProgram = program.sorted(using ordering)
    solve1(sortedProgram)

@main def main(): Unit = {

    val result1 = solve1(input)
    println(result1)

    val result2 = solve2(input)
    println(result2)

}