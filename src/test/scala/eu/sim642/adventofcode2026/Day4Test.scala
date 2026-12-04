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
}
