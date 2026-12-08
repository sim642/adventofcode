package eu.sim642.adventofcode2026

import Day8._
import org.scalatest.funsuite.AnyFunSuite

class Day8Test extends AnyFunSuite {

  val exampleInput =
    """Seed: abcde
      |Password start: 60
      |Password length: 8""".stripMargin

  test("Part 1 examples") {
    assert(Part1.findPassword(parseInput(exampleInput)) == "dceacbed")
  }

  test("Part 1 input answer") {
    assert(Part1.findPassword(parseInput(input)) == "swnsfqwnmbfqwrwn")
  }

  test("Part 2 examples") {
    assert(Part2.findPassword(parseInput(exampleInput)) == "edebcaac")
  }

  test("Part 2 input answer") {
    assert(Part2.findPassword(parseInput(input)) == "smbwqfsnrsmbfqnw")
  }
}
