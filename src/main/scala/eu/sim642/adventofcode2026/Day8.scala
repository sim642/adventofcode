package eu.sim642.adventofcode2026

import eu.sim642.adventofcodelib.NumberTheory

import scala.annotation.tailrec

object Day8 {

  case class Input(seed: String, start: Long, length: Int)

  trait Part {
    def findPassword(input: Input): String
  }

  object Part1 extends Part {
    override def findPassword(input: Input): String = {
      val Input(seed, start, length) = input

      @tailrec
      def find(i: Long): Char = {
        if (i < seed.length)
          seed(i.toInt)
        else {
          val n = i - seed.length // TODO: why not +1?
          val step = NumberTheory.triangularRoot(n) // more like stepsBefore
          val newI = step + (step - (n - NumberTheory.triangular(step)))
          find(newI)
        }
      }

      Seq.tabulate(length)(i => find(start + i)).mkString
    }
  }

  object Part2 extends Part {
    override def findPassword(input: Input): String =
      Part1.findPassword(input.copy(start = input.start + 100000000000000L))
  }

  def parseInput(input: String): Input = input match {
    case s"Seed: $seed\nPassword start: $start\nPassword length: $length" =>
      Input(seed, start.toInt - 1, length.toInt)
  }

  lazy val input: String = scala.io.Source.fromInputStream(getClass.getResourceAsStream("day8.txt")).mkString.trim

  def main(args: Array[String]): Unit = {
    println(Part1.findPassword(parseInput(input)))
    println(Part2.findPassword(parseInput(input)))
  }
}
