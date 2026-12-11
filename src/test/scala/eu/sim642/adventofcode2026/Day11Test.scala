package eu.sim642.adventofcode2026

import Day11.*
import Day11Test.*
import org.scalatest.Suites
import org.scalatest.funsuite.AnyFunSuite

class Day11Test extends Suites(
  new Part1Test,
  new BackwardSetPart2SolutionTest,
  new BackwardIntervalPart2SolutionTest,
  new ForwardIntervalPart2SolutionTest,
)

object Day11Test {

  val exampleInput =
    """acc = acc + 48 if acc < 460
      |acc = 1538 - acc
      |acc = 2109 - acc if acc > 1055
      |acc = acc + 513
      |acc = acc + -8 if acc > 1554
      |acc = 3937 - acc
      |acc = 4773 - acc if acc > 2385
      |acc = acc + 1 if acc > 2380
      |acc = 4765 - acc if acc < 2382
      |acc = acc + -1 if acc < 2384
      |acc = 4769 - acc if acc < 2385
      |acc = acc + -359""".stripMargin

  class Part1Test extends AnyFunSuite {

    test("Part 1 examples") {
      assert(Day11.run(parseFullInstructions(exampleInput)) == 3545)
    }

    test("Part 1 input answer") {
      assert(Day11.run(parseFullInstructions(input)) == 13916630)
    }
  }

  abstract class Part2SolutionTest(part2Solution: Part2Solution) extends AnyFunSuite {

    protected val testInput: Boolean = true

    test("Part 2 examples") {
      assert(part2Solution.count(parseFullInstructions(exampleInput)) == 40)
    }

    if (testInput) {
      test("Part 2 input answer") {
        assert(part2Solution.count(parseFullInstructions(input)) == 193503100371580L)
      }
    }
  }

  class BackwardSetPart2SolutionTest extends Part2SolutionTest(BackwardSetPart2Solution) {
    override protected val testInput: Boolean = false
  }

  class BackwardIntervalPart2SolutionTest extends Part2SolutionTest(BackwardIntervalPart2Solution)

  class ForwardIntervalPart2SolutionTest extends Part2SolutionTest(ForwardIntervalPart2Solution)
}
