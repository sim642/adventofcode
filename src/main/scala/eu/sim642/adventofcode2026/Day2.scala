package eu.sim642.adventofcode2026

import eu.sim642.adventofcodelib.IntegralImplicits.*
import eu.sim642.adventofcodelib.IteratorImplicits.*
import eu.sim642.adventofcodelib.IterableImplicits.*

object Day2 {

  type Program = String

  private val colorOrder = "roygbv"
  private val colorIndex = colorOrder.zipWithIndex.toMap

  def stepDistance(from: Int, to: Int): Int =
    1 + (to - (from + 1)) %+ colorOrder.length

  def totalDistance(program: Program): Int =
    ("r" + program).iterator.map(colorIndex).zipWithTail.map(stepDistance).sum

  def rearrangeProgram(program: Program): Program = {
    val initialRemaining = program.view.map(colorIndex).groupCount(identity)

    Seq.unfold((colorIndex('r'), initialRemaining))({ case (from, remaining) =>
      val bestStep = remaining.maxByOption({ case (color, count) => stepDistance(from, color) * (if (count > 0) 1 else 0) })
      bestStep match {
        case Some((color, count)) if count > 0 =>
          val newRemaining = remaining + (color -> (count - 1))
          Some((color, (color, newRemaining)))
        case _ => None
      }
    }).map(colorOrder).mkString
  }

  def totalRearrangedDistance(program: Program): Int =
    totalDistance(rearrangeProgram(program))

  lazy val input: String = scala.io.Source.fromInputStream(getClass.getResourceAsStream("day2.txt")).mkString.trim

  def main(args: Array[String]): Unit = {
    println(totalDistance(input))
    println(totalRearrangedDistance(input))
  }
}
