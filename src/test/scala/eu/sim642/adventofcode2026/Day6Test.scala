package eu.sim642.adventofcode2026

import Day6.*
import Day6Test.*
import org.scalatest.Suites
import org.scalatest.funsuite.AnyFunSuite

class Day6Test extends Suites(
  new GraphCenterPart1SolutionTest,
  new SolveGridPart1SolutionTest,
  new Part2Test,
)

object Day6Test {

  val exampleInput =
    """7-8
      |6-9,8
      |1-4,6
      |5-7,6,2
      |9-2,4
      |3-1
      |8-3""".stripMargin

  abstract class Part1SolutionTest(part1Solution: Part1Solution) extends AnyFunSuite {

    test("Part 1 examples") {
      assert(part1Solution.findCenter(parseLights(exampleInput)) == 6)
    }

    test("Part 1 input answer") {
      assert(part1Solution.findCenter(parseLights(input)) == 1245)
    }
  }

  class GraphCenterPart1SolutionTest extends Part1SolutionTest(GraphCenterPart1Solution)

  class SolveGridPart1SolutionTest extends Part1SolutionTest(SolveGridPart1Solution)


  class Part2Test extends AnyFunSuite {

    test("Part 2 input answer") {
      println(findCoordinates(parseLights(input)) == "39,40")
    }
  }
}
