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

  trait Part {
    def fewestInstructions(region: Region): Int

    def multiplyFewestInstructions(regions: Regions): Long =
      regions.map(fewestInstructions).map(_.toLong).product
  }

  object Part1 extends Part {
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

    override def fewestInstructions(region: Region): Int =
      findRobots(region).map(fewestRobotInstructions(region, _)).sum
  }

  def findShelters(region: Region): Seq[Pos] = {
    (for {
      (row, y) <- region.view.zipWithIndex
      (cell, x) <- row.view.zipWithIndex
      if cell == 'S'
    } yield Pos(x, y)).toSeq
  }

  object Part2 extends Part {
    def shelterDistances(region: Region, shelter: Pos): collection.Map[Pos, Int] = {
      val graphTraversal = new GraphTraversal[Pos] with UnitNeighbors[Pos] {
        override val startNode: Pos = shelter

        override def unitNeighbors(pos: Pos): IterableOnce[Pos] = {
          for {
            offset <- Pos.axisOffsets.view
            newPos = pos + offset
            if region(newPos) != '#'
          } yield newPos
        }
      }

      BFS.traverse(graphTraversal).distances
    }

    override def fewestInstructions(region: Region): Int = {
      val shelters = findShelters(region)
      val distances = shelters.map(shelterDistances(region, _))

      val graphSearch = new GraphSearch[Seq[Pos]] with UnitNeighbors[Seq[Pos]] with Heuristic[Seq[Pos]] {
        override val startNode: Seq[Pos] = findRobots(region)

        override def unitNeighbors(poss: Seq[Pos]): IterableOnce[Seq[Pos]] = {
          for {
            offset <- Pos.axisOffsets.view
          } yield poss.map(pos => {
            val newPos = pos + offset
            if (region(newPos) != '#')
              newPos
            else
              pos
          })
        }

        override def isTargetNode(poss: Seq[Pos], dist: Int): Boolean =
          poss.forall(pos => region(pos) == 'S')

        override def heuristic(poss: Seq[Pos]): Int =
          (poss lazyZip distances).map((pos, dists) => dists(pos)).max
      }

      AStar.search(graphSearch).target.get._2
    }
  }

  def parseRegion(s: String): Region = s.linesIterator.map(_.toVector).toVector

  def parseRegions(input: String): Regions = input.split("\n\n").toSeq.map(parseRegion)

  lazy val input: String = scala.io.Source.fromInputStream(getClass.getResourceAsStream("day10.txt")).mkString.trim

  def main(args: Array[String]): Unit = {
    println(Part1.multiplyFewestInstructions(parseRegions(input)))
    println(Part2.multiplyFewestInstructions(parseRegions(input)))
  }
}
