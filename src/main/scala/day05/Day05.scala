package day05

import scala.io.Source

val source = Source.fromResource("day05.in")
val input: Seq[Button] = source.getLines().next().split(" ").map {
    case "[oct]" => Button.Octalify
    case "[bksp]" => Button.ShiftRight
    case s"[*${digit}]" => Button.Multiply(digit.toInt)
    case s"[/${digit}]" => Button.Divide(digit.toInt)
    case s"[${target}->${replacement}]" => Button.Substitute(target.toInt, replacement.toInt)
    case s"[${newDigit}]" => Button.ShiftLeft(newDigit.toInt)
} .toSeq

enum Button:
    case ShiftLeft(leastSignificantDigit: Int)
    case Multiply(by: Int)
    case Divide(by: Int)
    case Substitute(target: Int, replacement: Int)
    case Octalify
    case ShiftRight
import day05.Button.*

type State = Int

def step(state: State, instruction: Button): State = instruction match {
    case ShiftLeft(leastSignificantDigit) => state * 10 + leastSignificantDigit
    case Multiply(by) => state * by
    case Divide(by) => state / by
    case Substitute(target, replacement) => state.toString.replace(intToChar(target), intToChar(replacement)).toInt
    case Octalify => Integer.toOctalString(state).toInt
    case ShiftRight => state / 10
}

def intToChar(value: Int): Char = (value + '0').toChar

def expandStates(states: Seq[State], buttons: Seq[Button]): Seq[State] =
    for state <- states; button <- buttons yield step(state, button)

def solve1(buttons: Seq[Button]): Int =
    Iterator.iterate(Seq(0))(states => expandStates(states, buttons))
        .drop(3)
        .next()
        .toSet
        .sum

def step2(state: State, button: Button): Option[State] =
    val potentialNextState = step(state, button)
    if potentialNextState >= 10000 then None else Some(potentialNextState)

def expandStates2(states: Set[State], buttons: Seq[Button]): Set[State] =
    for {
        state <- states
        button <- buttons
        nextState = step2(state, button)
        if nextState.isDefined
    } yield nextState.get

def solve2(buttons: Seq[Button]): Int = {
    var allSet: Set[Int] = Set(0)
    var liveSet: Set[Int] = Set(0)
    while {
        liveSet = expandStates2(liveSet, buttons) -- allSet
        liveSet.nonEmpty
    } do {
        allSet = allSet ++ liveSet
    }
    allSet.sum
}

@main def main(): Unit = {

    val result1 = solve1(input)
    println(result1)

    val result2 = solve2(input)
    println(result2)

}
