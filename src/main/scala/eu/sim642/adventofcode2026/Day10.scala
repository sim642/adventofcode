package eu.sim642.adventofcode2026

import eu.sim642.adventofcodelib.Grid
import eu.sim642.adventofcodelib.GridImplicits.*
import eu.sim642.adventofcodelib.graph.*
import eu.sim642.adventofcodelib.pos.Pos

object Day10 {

  type Region = Grid[Char]
  type Regions = Seq[Region]

  def findRobots(region: Region): Seq[Pos] = {
    (for {
      (row, y) <- region.view.zipWithIndex
      (cell, x) <- row.view.zipWithIndex
      if cell == '@'
    } yield Pos(x, y)).toSeq
  }

  def fewestRobotInstructions(region: Region, robot: Pos): Int = {
    val graphSearch = new GraphSearch[Pos] with UnitNeighbors[Pos] {
      override val startNode: Pos = robot

      override def unitNeighbors(pos: Pos): IterableOnce[Pos] = {
        for {
          offset <- Pos.axisOffsets.view
          newPos = pos + offset
          if region(newPos) != '#'
        } yield newPos
      }

      override def isTargetNode(pos: Pos, dist: Int): Boolean =
        region(pos) == 'S'
    }

    BFS.search(graphSearch).target.get._2
  }

  def fewestInstructions(region: Region): Int =
    findRobots(region).map(fewestRobotInstructions(region, _)).sum

  def multiplyFewestInstructions(regions: Regions): Long =
    regions.map(fewestInstructions).map(_.toLong).product

  def parseRegion(s: String): Region = s.linesIterator.map(_.toVector).toVector

  def parseRegions(input: String): Regions = input.split("\n\n").toSeq.map(parseRegion)

  lazy val input: String = scala.io.Source.fromInputStream(getClass.getResourceAsStream("day10.txt")).mkString.trim

  def main(args: Array[String]): Unit = {
    println(multiplyFewestInstructions(parseRegions(input)))
  }
}
