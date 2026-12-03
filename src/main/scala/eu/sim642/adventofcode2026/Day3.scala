package eu.sim642.adventofcode2026

import eu.sim642.adventofcodelib.Grid
import eu.sim642.adventofcodelib.GridImplicits.*
import eu.sim642.adventofcodelib.pos.Pos

object Day3 {

  def countSquares(grid: Grid[Boolean]): Int = {
    (for {
      (row, y) <- grid.view.zipWithIndex
      xs = row.view.zipWithIndex.filter(_._1).map(_._2).toIndexedSeq
      (x1, i) <- xs.iterator.zipWithIndex
      x2 <- xs.view.slice(i + 1, xs.size).iterator

      width = x2 - x1
      pos3 = Pos(x2, y + width)
      if grid.containsPos(pos3) && grid(pos3)
      pos4 = Pos(x1, y + width)
      if grid(pos4) // no need for containsPos
    } yield 1).sum
  }

  def parseGrid(input: String): Grid[Boolean] = input.linesIterator.map(_.toVector).toVector.mapGrid({
    case '#' => true
    case '.' => false
  })

  lazy val input: String = scala.io.Source.fromInputStream(getClass.getResourceAsStream("day3.txt")).mkString.trim

  def main(args: Array[String]): Unit = {
    println(countSquares(parseGrid(input)))
  }
}
