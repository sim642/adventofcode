package eu.sim642.adventofcode2026

import Day12.*
import Day12Test.*
import org.scalatest.Suites
import org.scalatest.funsuite.AnyFunSuite

class Day12Test extends Suites(
  new GeneralSolutionTest,
  new GeneralMiddleStartSolutionTest,
  new MiddleOnlySolutionTest,
)

object Day12Test {

  val exampleInput =
    """Room "T":
      |
      |92tt9
      |2929t
      |TTt2T
      |ttt29
      |99t9t
      |
      |##.##
      |##..#
      |..#..
      |#...#
      |##.##
      |
      |
      |Room "t":
      |
      |t9tt9
      |9t2tt
      |t9t9t
      |tt22t
      |9tt29
      |
      |##.##
      |##..#
      |..#..
      |#..##
      |##.##
      |
      |
      |Room "9":
      |
      |92229
      |ttt9t
      |t2ttt
      |t9t29
      |9tt9t
      |
      |##.##
      |###.#
      |..#..
      |#.###
      |##.##
      |
      |
      |Room "2":
      |
      |92299
      |222t2
      |222t2
      |9t222
      |29229
      |
      |##.##
      |#..##
      |..#..
      |##..#
      |##.##""".stripMargin

  abstract class SolutionTest(solution: Solution) extends AnyFunSuite {

    protected val testLarge: Boolean = true

    test("Part 1 examples") {
      assert(solution.fewestSteps(parseRooms(exampleInput), 0) == 6)
      assert(solution.fewestSteps(parseRooms(exampleInput), 1) == 40)

      if (testLarge) {
        assert(solution.fewestSteps(parseRooms(exampleInput)) == 19472200)
      }
    }

    if (testLarge) {
      test("Part 1 input answer") {
        assert(solution.fewestSteps(parseRooms(input)) == 797942033276968L)
      }
    }
  }

  class GeneralSolutionTest extends SolutionTest(GeneralSolution) {
    override protected val testLarge: Boolean = false
  }

  class GeneralMiddleStartSolutionTest extends SolutionTest(GeneralMiddleStartSolution)

  class MiddleOnlySolutionTest extends SolutionTest(MiddleOnlySolution)
}
