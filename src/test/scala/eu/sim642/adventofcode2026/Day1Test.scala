package eu.sim642.adventofcode2026

import Day1._
import org.scalatest.funsuite.AnyFunSuite

class Day1Test extends AnyFunSuite {

  val exampleInput =
    """57
      |57
      |55
      |57
      |76
      |78
      |57
      |45
      |43
      |78
      |43
      |76
      |43
      |78
      |57
      |45
      |57
      |76
      |43
      |43
      |76""".stripMargin

  test("Part 1 examples") {
    assert(Part1.multiplyIds(parseIds(exampleInput)) == 186276)
  }

  test("Part 1 input answer") {
    assert(Part1.multiplyIds(parseIds(input)) == 281965740)
  }

  test("Part 2 examples") {
    assert(Part2.multiplyIds(parseIds(exampleInput)) == 193050)
  }

  test("Part 2 input answer") {
    assert(Part2.multiplyIds(parseIds(input)) == 143638748)
  }
}
