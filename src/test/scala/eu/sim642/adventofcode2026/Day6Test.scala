package eu.sim642.adventofcode2026

import Day6._
import org.scalatest.funsuite.AnyFunSuite

class Day6Test extends AnyFunSuite {

  val exampleInput =
    """7-8
      |6-9,8
      |1-4,6
      |5-7,6,2
      |9-2,4
      |3-1
      |8-3""".stripMargin

  test("Part 1 examples") {
    assert(findCenter(parseLights(exampleInput)) == 6)
    assert(findCenter2(parseLights(exampleInput)) == 6)
  }

  test("Part 1 input answer") {
    assert(findCenter(parseLights(input)) == 1245)
    assert(findCenter2(parseLights(input)) == 1245)
  }

  test("Part 2 input answer") {
    println(findCoordinates(parseLights(input)) == "39,40")
  }
}
