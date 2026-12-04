package eu.sim642.adventofcode2026

import scala.annotation.tailrec

object Day4 {

  type Barcode = String

  def tryInstructions(barcode: Barcode, n: Int): Boolean = {

    @tailrec
    def helper(acc: IndexedSeq[Char], i: Int): Boolean = {
      if (i >= barcode.length)
        true
      else {
        (acc(i % n), barcode(i)) match {
          case (_, '?') => helper(acc, i + 1)
          case ('?', c) => helper(acc.updated(i % n, c), i + 1)
          case (c1, c2) if c1 == c2 => helper(acc, i + 1)
          case (_, _) => false
        }
      }
    }

    helper(IndexedSeq.fill(n)('?'), 0)
  }

  def minInstructions(barcode: Barcode): Int =
    (1 to barcode.length).find(tryInstructions(barcode, _)).get

  def totalInstructions(barcodes: Seq[Barcode]): Int =
    barcodes.map(minInstructions).sum

  def minInstructions2(barcodes: Seq[Barcode]): Int =
    minInstructions(barcodes.mkString(""))

  def parseBarcodes(input: String): Seq[Barcode] = input.linesIterator.toSeq

  lazy val input: String = scala.io.Source.fromInputStream(getClass.getResourceAsStream("day4.txt")).mkString.trim

  def main(args: Array[String]): Unit = {
    println(totalInstructions(parseBarcodes(input)))
    println(minInstructions2(parseBarcodes(input)))
  }
}
