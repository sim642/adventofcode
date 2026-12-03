package eu.sim642.adventofcode2026

import Day3._
import org.scalatest.funsuite.AnyFunSuite

class Day3Test extends AnyFunSuite {

  val exampleInput =
    """#...#
      |.....
      |.....
      |.....
      |#...#""".stripMargin

  val exampleInput2 =
    """.#..#
      |.....
      |.....
      |.#..#
      |.....""".stripMargin

  val exampleInput3 =
    """.....
      |.....
      |.##..
      |.##..
      |.....""".stripMargin

  val exampleInput4 =
    """#.###
      |.##.#
      |##.##
      |.#.#.
      |.##.#""".stripMargin

  val exampleInput5 =
    """#..#
      |.##.
      |.##.
      |#..#""".stripMargin

  val exampleInput6 =
    """#...#
      |.....
      |..#.#
      |.....
      |#.#.#""".stripMargin

  val exampleInput7 =
    """#...#..
      |.......
      |..#...#
      |.......
      |#...#..
      |.......
      |..#...#""".stripMargin

  val exampleInput8 =
    """.##..
      |.##.#
      |.....
      |#.##.
      |..##.""".stripMargin

  val exampleInput9 =
    """#.#.#
      |.....
      |#.#.#
      |.....
      |#.#.#""".stripMargin

  val exampleInput10 =
    """#####
      |#####
      |#####
      |#####
      |#####""".stripMargin

  test("Part 1 examples") {
    assert(countSquares(parseGrid(exampleInput)) == 1)
    assert(countSquares(parseGrid(exampleInput2)) == 1)
    assert(countSquares(parseGrid(exampleInput3)) == 1)
    assert(countSquares(parseGrid(exampleInput4)) == 1)

    assert(countSquares(parseGrid(exampleInput5)) == 2)
    assert(countSquares(parseGrid(exampleInput6)) == 2)
    assert(countSquares(parseGrid(exampleInput7)) == 2)
    assert(countSquares(parseGrid(exampleInput8)) == 2)

    assert(countSquares(parseGrid(exampleInput9)) == 5)

    assert(countSquares(parseGrid(exampleInput10)) == 30)
  }

  test("Part 1 input answer") {
    assert(countSquares(parseGrid(input)) == 309)
  }
}
