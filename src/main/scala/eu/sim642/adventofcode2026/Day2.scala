package eu.sim642.adventofcode2026

import eu.sim642.adventofcodelib.IntegralImplicits.*
import eu.sim642.adventofcodelib.IteratorImplicits.*
import eu.sim642.adventofcodelib.IterableImplicits.*

object Day2 {

  type Color = Int
  type Program = Seq[Color]

  private val colorOrder = "roygbv"
  private val colorIndex = colorOrder.zipWithIndex.toMap
  private val initialColor = 0

  def stepDistance(from: Color, to: Color): Int =
    1 + (to - (from + 1)) %+ colorOrder.length

  trait Part {
    def totalDistance(program: Program): Int
  }

  object Part1 extends Part {
    override def totalDistance(program: Program): Int =
      (initialColor +: program).iterator.zipWithTail.map(stepDistance).sum
  }

  object Part2 extends Part {
    def rearrangeProgram(program: Program): Program = {
      val initialRemaining = program.groupCount(identity)

      Seq.unfold((initialColor, initialRemaining))({ case (from, remaining) =>
        val bestStep = remaining.maxByOption({ case (color, _) => stepDistance(from, color) })
        bestStep match {
          case Some((color, count)) =>
            val newRemaining = {
              if (count > 1)
                remaining + (color -> (count - 1))
              else
                remaining - color
            }
            Some((color, (color, newRemaining)))
          case None => None
        }
      })
    }

    override def totalDistance(program: Program): Int =
      Part1.totalDistance(rearrangeProgram(program))
  }

  def parseProgram(input: String): Program = input.map[Int](colorIndex)

  lazy val input: String = scala.io.Source.fromInputStream(getClass.getResourceAsStream("day2.txt")).mkString.trim

  def main(args: Array[String]): Unit = {
    println(Part1.totalDistance(parseProgram(input)))
    println(Part2.totalDistance(parseProgram(input)))
  }
}
