package eu.sim642.adventofcode2026

import Day9._
import org.scalatest.funsuite.AnyFunSuite

class Day9Test extends AnyFunSuite {

  val exampleInput =
    """...#..
      |......
      |F...F.
      |L..7..
      |......
      |...#..""".stripMargin

  val exampleInput2 =
    """F-7
      ||#|
      |L-J""".stripMargin

  val exampleInput3 =
    """..........
      |.|.F..|...
      |..|....-..
      |...L.F-..J
      |L...#...-.
      |.....-...|
      |..7#L..|..
      ||.........
      |..||..-.-.
      |..........""".stripMargin

  test("Part 1 examples") {
    assert(deducedPrintTime(parseGrid(exampleInput)) == 290521)
    assert(deducedPrintTime(parseGrid(exampleInput2)) == 50104)
    assert(deducedPrintTime(parseGrid(exampleInput3)) == 1853455)
  }

  test("Part 1 input answer") {
    assert(deducedPrintTime(parseGrid(input)) == 8151236441L)
  }

  test("Part 2 examples") {
    assert(connectedPrintTime(parseGrid(exampleInput)) == 662985)
    assert(connectedPrintTime(parseGrid(exampleInput3)) == 2663193)
  }

  ignore("Part 2 input answer") { // TODO: optimize (~13s)
    assert(connectedPrintTime(parseGrid(input)) == 8828099725L)
  }
}
