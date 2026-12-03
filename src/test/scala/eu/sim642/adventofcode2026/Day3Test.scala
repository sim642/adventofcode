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

  val exampleInput11 = exampleInput

  val exampleInput12 =
    """.#...
      |....#
      |.....
      |#....
      |...#.""".stripMargin

  val exampleInput13 =
    """..#..
      |.....
      |#...#
      |.....
      |..#..""".stripMargin

  val exampleInput14 =
    """....#..
      |.......
      |#......
      |.......
      |......#
      |.......
      |..#....""".stripMargin

  val exampleInput15 =
    """#..#..#
      |.......
      |.......
      |#..#..#
      |.......
      |.......
      |#..#..#""".stripMargin

  val exampleInput16 =
    """..#....
      |....#..
      |.#....#
      |...#...
      |#....#.
      |..#....
      |....#..""".stripMargin

  val exampleInput17 =
    """#.###
      |.##.#
      |##.##
      |.#.#.
      |.##.#""".stripMargin

  val exampleInput18 =
    """#######
      |#######
      |#######
      |#######
      |#######
      |#######
      |#######""".stripMargin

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

  test("Part 2 examples") {
    assert(countRotatedSquares(parseGrid(exampleInput11)) == 1)
    assert(countRotatedSquares(parseGrid(exampleInput12)) == 1)
    assert(countRotatedSquares(parseGrid(exampleInput13)) == 1)
    assert(countRotatedSquares(parseGrid(exampleInput14)) == 1)

    assert(countRotatedSquares(parseGrid(exampleInput15)) == 6)
    assert(countRotatedSquares(parseGrid(exampleInput16)) == 6)

    assert(countRotatedSquares(parseGrid(exampleInput17)) == 5)

    assert(countRotatedSquares(parseGrid(exampleInput18)) == 196)
  }

  test("Part 2 input answer") {
    assert(countRotatedSquares(parseGrid(input)) == 1321)
  }
}
