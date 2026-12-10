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
    assert(Part1.multiplyFewestInstructions(parseRegions(exampleInput)) == 48384)
  }

  test("Part 1 input answer") {
    assert(Part1.multiplyFewestInstructions(parseRegions(input)) == 41523609600L)
  }

  test("Part 2 examples") {
    val regions = parseRegions(exampleInput)
    assert(Part2.fewestInstructions(regions(0)) == 21)
    assert(Part2.fewestInstructions(regions(1)) == 16)
    assert(Part2.fewestInstructions(regions(2)) == 34)
  }

  ignore("Part 2 input answer") { // TODO: optimize (~14s)
    assert(Part2.multiplyFewestInstructions(parseRegions(input)) == 861772800)
  }
}
