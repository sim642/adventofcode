package eu.sim642.adventofcode2026

import Day2._
import org.scalatest.funsuite.AnyFunSuite

class Day2Test extends AnyFunSuite {

  val exampleInput = "obbvb"
  val exampleInput2 = "roygbv"
  val exampleInput3 = "vbgyor"
  val exampleInput4 = "vvvvvv"

  val exampleInput5 = "rybryb"
  val exampleInput6 = "vrvbvg"
  val exampleInput7 = "groovyyoyo"
  val exampleInput8 = "roygbvroygbvroygbv"

  test("Part 1 examples") {
    assert(totalDistance(exampleInput) == 16)
    assert(totalDistance(exampleInput2) == 11)
    assert(totalDistance(exampleInput3) == 30)
    assert(totalDistance(exampleInput4) == 35)
  }

  test("Part 1 input answer") {
    assert(totalDistance(input) == 3645)
  }

  test("Part 2 examples") {
    assert(rearrangeProgram(exampleInput5) == "rrbbyy")
    assert(rearrangeProgram(exampleInput6) == "rvvvbg")

    assert(totalRearrangedDistance(exampleInput5) == 32)
    assert(totalRearrangedDistance(exampleInput6) == 33)
    assert(totalRearrangedDistance(exampleInput7) == 55)
    assert(totalRearrangedDistance(exampleInput8) == 103)
  }

  test("Part 2 input answer") {
    assert(totalRearrangedDistance(input) == 5887)
  }
}
