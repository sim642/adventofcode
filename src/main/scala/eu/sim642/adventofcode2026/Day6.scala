package eu.sim642.adventofcode2026

import eu.sim642.adventofcodelib.Grid
import eu.sim642.adventofcodelib.graph.*
import eu.sim642.adventofcode2020.Day20.OrientationGridOps
import eu.sim642.adventofcodelib.pos.Pos
import eu.sim642.adventofcodelib.GridImplicits._

import scala.collection.SeqView

object Day6 {

  type Light = Int

  trait Part1Solution {
    def findCenter(lights: Seq[(Light, Light)]): Light
  }

  /**
   * Solution, which finds the graph center using distances.
   */
  object GraphCenterPart1Solution extends Part1Solution {
    override def findCenter(lights: Seq[(Light, Light)]): Light = {
      val lightNeighbors = lights.foldLeft(Map.empty[Light, Set[Light]].withDefaultValue(Set.empty))({ case (acc, (x, y)) =>
        acc + (x -> (acc(x) + y)) + (y -> (acc(y) + x))
      })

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

  def solveGrid(lights: Seq[(Light, Light)]): Grid[Light] = {
    val lightNeighbors = lights.foldLeft(Map.empty[Light, Set[Light]].withDefaultValue(Set.empty))({ case (acc, (x, y)) =>
      acc + (x -> (acc(x) + y)) + (y -> (acc(y) + x))
    })

    def solveRow1(prev: Light, light: Light): List[Light] = {
      val candidates = lightNeighbors(light).filter(neighbor => lightNeighbors(neighbor).size <= 3) - prev
      val candidate = candidates.head
      if (lightNeighbors(candidate).size == 2) // reached corner
        List(light, candidate)
      else
        light :: solveRow1(light, candidate)
    }

    def solveRow(prevRow: List[Light], prev: Light): List[Light] = {
      prevRow match {
        case pprev :: prev2 :: newPrevRow =>
          val newLight = ((lightNeighbors(prev) & lightNeighbors(prev2)) - pprev).head
          newLight :: solveRow(prev2 :: newPrevRow, newLight)
        case _ => Nil
      }
    }

    def solve(pprev: Light, prevRow: List[Light]): List[List[Light]] = {
      val light = prevRow.head
      val candidates = lightNeighbors(light).filter(neighbor => lightNeighbors(neighbor).size <= 3) - prevRow(1) - pprev
      val candidate = candidates.head
      val newRow = candidate :: solveRow(prevRow, candidate)
      if (lightNeighbors(candidate).size == 2) // reached corner
        List(newRow)
      else
        newRow :: solve(light, newRow)
    }

    val row1 = solveRow1(-1, lightNeighbors.find(_._2.size == 2).get._1)
    val rows = solve(-1, row1)
    val grid = row1 :: rows
    //println(grid)

    grid.map(_.toVector).toVector
  }

  /**
   * Solution, which solves the grid to find the center.
   */
  object SolveGridPart1Solution extends Part1Solution {
    override def findCenter(lights: Seq[(Light, Light)]): Light = {
      val grid = solveGrid(lights)
      val n = grid.size
      grid(n / 2)(n / 2)
    }
  }

  def findCoordinates(lights: Seq[(Light, Light)]): String = {
    val grid = solveGrid(lights)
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

  def parseLine(s: String): SeqView[(Light, Light)] = s match {
    case s"$x-$ys" =>
      val xInt = x.toInt
      ys.split(',').view.map(y => (xInt, y.toInt))
  }

  def parseLights(input: String): Seq[(Light, Light)] = input.linesIterator.flatMap(parseLine).toSeq

  lazy val input: String = scala.io.Source.fromInputStream(getClass.getResourceAsStream("day6.txt")).mkString.trim

  def main(args: Array[String]): Unit = {
    println(SolveGridPart1Solution.findCenter(parseLights(input)))
    println(findCoordinates(parseLights(input)))
  }
}
