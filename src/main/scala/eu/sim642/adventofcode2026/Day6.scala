package eu.sim642.adventofcode2026

import eu.sim642.adventofcodelib.Grid
import eu.sim642.adventofcodelib.graph.*
import eu.sim642.adventofcode2020.Day20.OrientationGridOps
import eu.sim642.adventofcodelib.pos.Pos
import eu.sim642.adventofcodelib.GridImplicits.*

import scala.annotation.tailrec
import scala.collection.SeqView

object Day6 {

  type Light = Int
  type LightNeighbors = Map[Light, Set[Light]]

  trait Part1Solution {
    def findCenter(lightNeighbors: LightNeighbors): Light
  }

  /**
   * Solution, which finds the graph center using distances.
   */
  object GraphCenterPart1Solution extends Part1Solution {
    override def findCenter(lightNeighbors: LightNeighbors): Light = {

      def lightDistances(light: Light): collection.Map[Light, Int] = {
        val graphTraversal = new GraphTraversal[Light] with UnitNeighbors[Light] {
          override val startNode: Light = light

          override def unitNeighbors(light: Light): IterableOnce[Light] = lightNeighbors(light)
        }

        BFS.traverse(graphTraversal).distances
      }

      lightNeighbors.keys.minBy(light => lightDistances(light).values.max)
    }
  }

  def solveGrid(lightNeighbors: LightNeighbors): Grid[Light] = {

    @tailrec
    def solveRow1(light: Light, acc: List[Light]): List[Light] = {
      val prev = acc.headOption.getOrElse(-1) // HACK
      val candidates = lightNeighbors(light).filter(neighbor => lightNeighbors(neighbor).size <= 3) - prev
      val candidate = candidates.head
      if (lightNeighbors(candidate).size == 2) // reached corner
        (candidate :: light :: acc).reverse
      else
        solveRow1(candidate, light :: acc)
    }

    @tailrec
    def solveRow(prevRow: List[Light], prev: Light, acc: List[Light]): List[Light] = {
      prevRow match {
        case pprev :: prev2 :: newPrevRow =>
          val newLight = ((lightNeighbors(prev) & lightNeighbors(prev2)) - pprev).head
          solveRow(prev2 :: newPrevRow, newLight, newLight :: acc)
        case _ => acc.reverse
      }
    }

    @tailrec
    def solve(prevRow: List[Light], acc: List[List[Light]]): List[List[Light]] = {
      val pprev = acc.headOption.flatMap(_.headOption).getOrElse(-1) // HACK
      val light = prevRow.head
      val candidates = lightNeighbors(light).filter(neighbor => lightNeighbors(neighbor).size <= 3) - prevRow(1) - pprev
      val candidate = candidates.head
      val newRow = candidate :: solveRow(prevRow, candidate, Nil)
      if (lightNeighbors(candidate).size == 2) // reached corner
        (newRow :: prevRow :: acc).reverse
      else
        solve(newRow, prevRow :: acc)
    }

    val row1 = solveRow1(lightNeighbors.find(_._2.size == 2).get._1, Nil)
    val grid = solve(row1, Nil)
    //println(grid)

    grid.map(_.toVector).toVector
  }

  /**
   * Solution, which solves the grid to find the center.
   */
  object SolveGridPart1Solution extends Part1Solution {
    override def findCenter(lightNeighbors: LightNeighbors): Light = {
      val grid = solveGrid(lightNeighbors)
      val n = grid.size
      grid(n / 2)(n / 2)
    }
  }

  def findCoordinates(lightNeighbors: LightNeighbors): String = {
    val grid = solveGrid(lightNeighbors)
    (for {
      grid2 <- grid.orientations
      pos1 = grid2.posOf(1)
      d = Pos(47, 30) - pos1
      pos2 = Pos(29, 59) - d
      if grid2.containsPos(pos2) && grid2(pos2) == 2
      pos3 = Pos(56, 35) - d
      if grid2.containsPos(pos3) && grid2(pos3) == 3
      pos = grid2.posOf(2026) + d
    } yield s"${pos.x},${pos.y}").head
  }


  def lightNeighbors(lights: Seq[(Light, Light)]): LightNeighbors = {
    lights.foldLeft(Map.empty.withDefaultValue(Set.empty))({ case (acc, (x, y)) =>
      acc + (x -> (acc(x) + y)) + (y -> (acc(y) + x))
    })
  }

  def parseLine(s: String): SeqView[(Light, Light)] = s match {
    case s"$x-$ys" =>
      val xInt = x.toInt
      ys.split(',').view.map(y => (xInt, y.toInt))
  }

  def parseLights(input: String): LightNeighbors = lightNeighbors(input.linesIterator.flatMap(parseLine).toSeq)

  lazy val input: String = scala.io.Source.fromInputStream(getClass.getResourceAsStream("day6.txt")).mkString.trim

  def main(args: Array[String]): Unit = {
    println(SolveGridPart1Solution.findCenter(parseLights(input)))
    println(findCoordinates(parseLights(input)))
  }
}
