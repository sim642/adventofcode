package eu.sim642.adventofcode2026

import Day4._
import org.scalatest.funsuite.AnyFunSuite

class Day4Test extends AnyFunSuite {

  val exampleInput =
    """rgbrgbrgbr
      |?rv
      |o??v???y
      |??bg?v??
      |??b?????
      |???""".stripMargin

  val exampleInput2 =
    """rro??
      |?g
      |?g???
      |??r?????
      |??g?
      |??
      |yy?v?o
      |???v
      |b?g??
      |?y??v?or
      |????r?o
      |??
      |?????
      |?r??v?r""".stripMargin

  test("Part 1 examples") {
    val barcodes = parseBarcodes(exampleInput)
    assert(minInstructions(barcodes(0)) == 3)
    assert(minInstructions(barcodes(1)) == 2)
    assert(minInstructions(barcodes(2)) == 5)
    assert(minInstructions(barcodes(3)) == 4)
    assert(minInstructions(barcodes(4)) == 1)
    assert(minInstructions(barcodes(5)) == 1)

    assert(totalInstructions(barcodes) == 16)
  }

  test("Part 1 input answer") {
    assert(totalInstructions(parseBarcodes(input)) == 7990)
  }

  test("Part 2 examples") {
    assert(minInstructions2(parseBarcodes(exampleInput2)) == 16)
  }

  test("Part 2 input answer") {
    assert(minInstructions2(parseBarcodes(input)) == 1729)
  }
}
