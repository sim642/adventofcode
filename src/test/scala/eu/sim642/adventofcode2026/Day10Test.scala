package eu.sim642.adventofcode2026

import Day10._
import org.scalatest.funsuite.AnyFunSuite

class Day10Test extends AnyFunSuite {

  val exampleInput =
    """###################
      |#@#...#@....#@....#
      |#.#.#.#.###.#.#####
      |#...#.#.#.#.#.#...#
      |#.#####.#.#.#.#.#.#
      |#....S#...#S#...#S#
      |###################
      |
      |#########################
      |#@..#.#@....#@..#.#@....#
      |#.###.#.#####.#.#.#####.#
      |#.....#.#...#.#.#.#.#...#
      |#####.#.#.###.###.#.#.###
      |#....S#....S#....S#....S#
      |#########################
      |
      |#########################
      |#@..#...#@....#.#@......#
      |#.#.#.#.#.#####.#.#.#####
      |#.#...#.#.#.....#.#.....#
      |#.#######.#.###.#.#####.#
      |#...#...#.#...#.#.#...#.#
      |#.#.#.###.###.#.#.###.#.#
      |#.#....S#.....#S#...#..S#
      |#########################""".stripMargin

  test("Part 1 examples") {
    assert(multiplyFewestInstructions(parseRegions(exampleInput)) == 48384)
  }

  test("Part 1 input answer") {
    assert(multiplyFewestInstructions(parseRegions(input)) == 41523609600L)
  }
}
