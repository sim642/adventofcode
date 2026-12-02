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
    import Part1._

    assert(totalDistance(parseProgram(exampleInput)) == 16)
    assert(totalDistance(parseProgram(exampleInput2)) == 11)
    assert(totalDistance(parseProgram(exampleInput3)) == 30)
    assert(totalDistance(parseProgram(exampleInput4)) == 35)
  }

  test("Part 1 input answer") {
    assert(Part1.totalDistance(parseProgram(input)) == 3645)
  }

  test("Part 2 examples") {
    import Part2._

    assert(rearrangeProgram(parseProgram(exampleInput5)) == parseProgram("rrbbyy"))
    assert(rearrangeProgram(parseProgram(exampleInput6)) == parseProgram("rvvvbg"))

    assert(totalDistance(parseProgram(exampleInput5)) == 32)
    assert(totalDistance(parseProgram(exampleInput6)) == 33)
    assert(totalDistance(parseProgram(exampleInput7)) == 55)
    assert(totalDistance(parseProgram(exampleInput8)) == 103)
  }

  test("Part 2 input answer") {
    assert(Part2.totalDistance(parseProgram(input)) == 5887)
  }
}
