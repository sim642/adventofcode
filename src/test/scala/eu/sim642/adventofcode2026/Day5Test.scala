package eu.sim642.adventofcode2026

import Day5.*
import eu.sim642.adventofcode2026.Day5.Button.*
import org.scalatest.funsuite.AnyFunSuite

class Day5Test extends AnyFunSuite {

  val exampleInput =
    "[9] [*9] [/2] [1->9] [oct] [bksp]"

  test("Part 1 examples") {
    assert(pressButton(0, Num(3)) == 3)
    assert(pressButton(3, Num(3)) == 33)
    assert(pressButton(0, Mul(11)) == 0)
    assert(pressButton(123, Mul(11)) == 1353)
    assert(pressButton(118, Div(7)) == 16)
    assert(pressButton(16, Div(7)) == 2)
    assert(pressButton(101, Replace(1, 8)) == 808)
    assert(pressButton(0, Replace(0, 8)) == 8)
    assert(pressButton(123, Oct) == 173)
    assert(pressButton(173, Oct) == 255)
    assert(pressButton(26, Bksp) == 2)
    assert(pressButton(2, Bksp) == 0)
    assert(pressButton(0, Bksp) == 0)

    assert(Part1.sumReachable(parseButtons(exampleInput)) == 4268)
  }

  test("Part 1 input answer") {
    assert(Part1.sumReachable(parseButtons(input)) == 19096)
  }

  test("Part 2 examples") {
    assert(Part2.sumReachable(parseButtons(exampleInput)) == 35332647)
  }

  test("Part 2 input answer") {
    assert(Part2.sumReachable(parseButtons(input)) == 40829482)
  }
}
