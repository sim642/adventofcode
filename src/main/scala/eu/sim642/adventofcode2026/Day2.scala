package eu.sim642.adventofcode2026

import eu.sim642.adventofcodelib.IntegralImplicits.*
import eu.sim642.adventofcodelib.IteratorImplicits.*

object Day2 {

  type Program = String

  private val colorOrder = "roygbv"
  private val colorIndex = colorOrder.zipWithIndex.toMap

  def stepDistance(from: Int, to: Int): Int =
    1 + (to - (from + 1)) %+ colorOrder.length

  def totalDistance(program: Program): Int =
    ("r" + program).iterator.map(colorIndex).zipWithTail.map(stepDistance).sum

  lazy val input: String = scala.io.Source.fromInputStream(getClass.getResourceAsStream("day2.txt")).mkString.trim

  def main(args: Array[String]): Unit = {
    println(totalDistance(input))
  }
}
