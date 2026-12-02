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
    assert(totalDistance(parseProgram(exampleInput)) == 16)
    assert(totalDistance(parseProgram(exampleInput2)) == 11)
    assert(totalDistance(parseProgram(exampleInput3)) == 30)
    assert(totalDistance(parseProgram(exampleInput4)) == 35)
  }

  test("Part 1 input answer") {
    assert(totalDistance(parseProgram(input)) == 3645)
  }

  test("Part 2 examples") {
    assert(rearrangeProgram(parseProgram(exampleInput5)) == parseProgram("rrbbyy"))
    assert(rearrangeProgram(parseProgram(exampleInput6)) == parseProgram("rvvvbg"))

    assert(totalRearrangedDistance(parseProgram(exampleInput5)) == 32)
    assert(totalRearrangedDistance(parseProgram(exampleInput6)) == 33)
    assert(totalRearrangedDistance(parseProgram(exampleInput7)) == 55)
    assert(totalRearrangedDistance(parseProgram(exampleInput8)) == 103)
  }

  test("Part 2 input answer") {
    assert(totalRearrangedDistance(parseProgram(input)) == 5887)
  }
}
