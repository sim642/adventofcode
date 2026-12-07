package eu.sim642.adventofcode2026

import Day7._
import org.scalatest.funsuite.AnyFunSuite

class Day7Test extends AnyFunSuite {

  val exampleInput =
    """A is at 10606,13707
      |B is +17,-161 from A
      |C is -91,+60 from D
      |E is at 10379,13888
      |G is +0,-0 from H
      |SHOVEL is between F and C
      |F is at 9960,13817
      |D is between E and B""".stripMargin

  test("Part 1 examples") {
    assert(findShovel(parseLocationInstructions(exampleInput)) == "10185,13797")
  }

  test("Part 1 input answer") {
    assert(findShovel(parseLocationInstructions(input)) == "14615,12431")
  }

  test("Part 2 input answer") {
    assert(findBarrel(parseLocationInstructions(input)) == "13231,15187")
  }
}
