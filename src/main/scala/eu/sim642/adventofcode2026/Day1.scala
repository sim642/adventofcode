package eu.sim642.adventofcode2026

import eu.sim642.adventofcodelib.IterableImplicits.*

object Day1 {

  trait Part {
    val countOrdering: Ordering[Int]

    def multiplyIds(ids: Seq[Int]): Int = {
      ids
        .groupCount(identity)
        .toSeq
        .sortBy(_._2)(using countOrdering)
        .take(3)
        .map(_._1)
        .product
    }
  }

  object Part1 extends Part {
    override val countOrdering: Ordering[Int] = Ordering[Int].reverse // most common
  }

  object Part2 extends Part {
    override val countOrdering: Ordering[Int] = Ordering[Int] // least common
  }

  def parseIds(input: String): Seq[Int] = input.linesIterator.map(_.toInt).toSeq

  lazy val input: String = scala.io.Source.fromInputStream(getClass.getResourceAsStream("day1.txt")).mkString.trim

  def main(args: Array[String]): Unit = {
    println(Part1.multiplyIds(parseIds(input)))
    println(Part2.multiplyIds(parseIds(input)))
  }
}
