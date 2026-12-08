package eu.sim642.adventofcode2026

import Day8._
import org.scalatest.funsuite.AnyFunSuite

class Day8Test extends AnyFunSuite {

  val exampleInput =
    """Seed: abcde
      |Password start: 60
      |Password length: 8""".stripMargin

  test("Part 1 examples") {
    assert(findPassword(parseInput(exampleInput)) == "dceacbed")
  }

  test("Part 1 input answer") {
    assert(findPassword(parseInput(input)) == "swnsfqwnmbfqwrwn")
  }

  test("Part 2 examples") {
    assert(findPassword2(parseInput(exampleInput)) == "edebcaac")
  }

  test("Part 2 input answer") {
    assert(findPassword2(parseInput(input)) == "smbwqfsnrsmbfqnw")
  }
}
