package eu.sim642.adventofcode2026

import Day7.*
import Day7Test.*
import org.scalatest.Suites
import org.scalatest.funsuite.AnyFunSuite

class Day7Test extends Suites(
  new TopDownSolutionTest,
  new GaussianEliminationSolutionTest,
)

object Day7Test {

  val exampleInput =
    """A is at 10606,13707
      |B is +17,-161 from A
      |C is -91,+60 from D
      |E is at 10379,13888
      |G is +0,-0 from H
      |SHOVEL is between F and C
      |F is at 9960,13817
      |D is between E and B""".stripMargin

  abstract class SolutionTest(solution: Solution) extends AnyFunSuite {

    test("Part 1 examples") {
      assert(solution.findShovel(parseLocationInstructions(exampleInput)) == "10185,13797")
    }

    test("Part 1 input answer") {
      assert(solution.findShovel(parseLocationInstructions(input)) == "14615,12431")
    }

    protected val testPart2: Boolean = true

    if (testPart2) {
      test("Part 2 input answer") {
        assert(solution.findBarrel(parseLocationInstructions(input)) == "13231,15187")
      }
    }
  }

  class TopDownSolutionTest extends SolutionTest(TopDownSolution) {
    override protected val testPart2: Boolean = false
  }

  class GaussianEliminationSolutionTest extends SolutionTest(GaussianEliminationSolution)
}
