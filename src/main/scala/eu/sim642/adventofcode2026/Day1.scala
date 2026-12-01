package eu.sim642.adventofcode2026

import eu.sim642.adventofcodelib.IterableImplicits.*

object Day1 {

  def multiplyCommonIds(ids: Seq[Int]): Int = {
    ids
      .groupCount(identity)
      .toSeq
      .sortBy(-_._2)
      .take(3)
      .map(_._1)
      .product
  }

  def multiplyRareIds(ids: Seq[Int]): Int = {
    ids
      .groupCount(identity)
      .toSeq
      .sortBy(_._2)
      .take(3)
      .map(_._1)
      .product
  }

  def parseIds(input: String): Seq[Int] = input.linesIterator.map(_.toInt).toSeq

  lazy val input: String = scala.io.Source.fromInputStream(getClass.getResourceAsStream("day1.txt")).mkString.trim

  def main(args: Array[String]): Unit = {
    println(multiplyCommonIds(parseIds(input)))
    println(multiplyRareIds(parseIds(input)))
  }
}
