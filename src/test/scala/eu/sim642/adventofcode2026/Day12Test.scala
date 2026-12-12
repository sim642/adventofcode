package eu.sim642.adventofcode2026

import Day12._
import org.scalatest.funsuite.AnyFunSuite

class Day12Test extends AnyFunSuite {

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

  test("Part 1 examples") {
    assert(fewestSteps(parseRooms(exampleInput), 0) == 6)
    assert(fewestSteps(parseRooms(exampleInput), 1) == 40)
    assert(fewestSteps(parseRooms(exampleInput)) == 19472200)
  }

  test("Part 1 input answer") {
    assert(fewestSteps(parseRooms(input)) == 797942033276968L)
  }
}
