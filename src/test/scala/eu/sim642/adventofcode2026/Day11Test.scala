package eu.sim642.adventofcode2026

import Day11._
import org.scalatest.funsuite.AnyFunSuite

class Day11Test extends AnyFunSuite {

  val exampleInput =
    """acc = acc + 48 if acc < 460
      |acc = 1538 - acc
      |acc = 2109 - acc if acc > 1055
      |acc = acc + 513
      |acc = acc + -8 if acc > 1554
      |acc = 3937 - acc
      |acc = 4773 - acc if acc > 2385
      |acc = acc + 1 if acc > 2380
      |acc = 4765 - acc if acc < 2382
      |acc = acc + -1 if acc < 2384
      |acc = 4769 - acc if acc < 2385
      |acc = acc + -359""".stripMargin

  test("Part 1 examples") {
    assert(Day11.run(parseFullInstructions(exampleInput)) == 3545)
  }

  test("Part 1 input answer") {
    assert(Day11.run(parseFullInstructions(input)) == 13916630)
  }

  test("Part 2 examples") {
    assert(count(parseFullInstructions(exampleInput)) == 40)
  }

  test("Part 2 input answer") {
    assert(count(parseFullInstructions(input)) == 193503100371580L)
  }
}
