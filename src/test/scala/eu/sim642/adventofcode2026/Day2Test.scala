package eu.sim642.adventofcode2026

import Day2._
import org.scalatest.funsuite.AnyFunSuite

class Day2Test extends AnyFunSuite {

  val exampleInput = "obbvb"
  val exampleInput2 = "roygbv"
  val exampleInput3 = "vbgyor"
  val exampleInput4 = "vvvvvv"

  test("Part 1 examples") {
    assert(totalDistance(exampleInput) == 16)
    assert(totalDistance(exampleInput2) == 11)
    assert(totalDistance(exampleInput3) == 30)
    assert(totalDistance(exampleInput4) == 35)
  }

  test("Part 1 input answer") {
    assert(totalDistance(input) == 3645)
  }
}
