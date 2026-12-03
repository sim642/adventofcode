package eu.sim642.adventofcode2026

import eu.sim642.adventofcodelib.Grid
import eu.sim642.adventofcodelib.GridImplicits.*
import eu.sim642.adventofcodelib.pos.Pos
import eu.sim642.adventofcode2018.Day13.*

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

  def countRotatedSquares(grid: Grid[Boolean]): Int = {
    val poss =
      (for {
        (row, y) <- grid.view.zipWithIndex
        (cell, x) <- row.view.zipWithIndex
        pos = Pos(x, y)
        if grid(pos)
      } yield pos).toSet

    // TODO: optimize?
    (for {
      pos1 <- poss.iterator
      pos2 <- poss.iterator
      if pos1.x < pos2.x && pos1.y <= pos2.y

      d = pos2 - pos1
      d2 = d.right
      pos3 = pos2 + d2
      if grid.containsPos(pos3) && grid(pos3)
      pos4 = pos3 - d
      if grid.containsPos(pos4) && grid(pos4) // need containsPos here
    } yield 1).sum
  }

  def parseGrid(input: String): Grid[Boolean] = input.linesIterator.map(_.toVector).toVector.mapGrid({
    case '#' => true
    case '.' => false
  })

  lazy val input: String = scala.io.Source.fromInputStream(getClass.getResourceAsStream("day3.txt")).mkString.trim

  def main(args: Array[String]): Unit = {
    println(countSquares(parseGrid(input)))
    println(countRotatedSquares(parseGrid(input)))
  }
}
