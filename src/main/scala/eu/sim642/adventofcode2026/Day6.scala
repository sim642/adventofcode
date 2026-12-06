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

    def isCorner(light: Light): Boolean = lightNeighbors(light).size == 2
    def isEdge(light: Light): Boolean = lightNeighbors(light).size <= 3

    @tailrec
    def solveEdge(light: Light, forbidden: Option[Light], acc: List[Light]): List[Light] = {
      val candidates = lightNeighbors(light).filter(isEdge) -- forbidden.toSet
      val newLight = candidates.head
      val newAcc = light :: acc
      if (isCorner(newLight)) // reached corner
        (newLight :: newAcc).reverse // TODO: keep unreversed?
      else
        solveEdge(newLight, Some(light), newAcc)
    }

    @tailrec
    def solveRow(prevRow: List[Light], light: Light, acc: List[Light]): List[Light] = {
      val newAcc = light :: acc
      prevRow match {
        case forbidden :: (newPrevRow@(prevRowLight :: _)) =>
          val newLight = ((lightNeighbors(light) & lightNeighbors(prevRowLight)) - forbidden).head
          solveRow(newPrevRow, newLight, newAcc)
        case _ => newAcc.reverse // TODO: keep unreversed?
      }
    }

    @tailrec
    def solve(col0: List[Light], prevRow: List[Light], acc: List[List[Light]]): List[List[Light]] = {
      val newAcc = prevRow :: acc
      col0 match {
        case Nil => newAcc.reverse // TODO: keep unreversed?
        case light :: newCol0 =>
          val row = solveRow(prevRow, light, Nil)
          solve(newCol0, row, newAcc)
      }
    }

    val corner = lightNeighbors.keys.find(isCorner).get
    val row0 = solveEdge(corner, None, Nil)
    val col0 = solveEdge(corner, Some(row0(1)), Nil)
    val grid = solve(col0.tail, row0, Nil)

    grid.map(_.toVector).toVector
  }

  /**
   * Solution, which solves the grid to find the center.
   */
  object SolveGridPart1Solution extends Part1Solution {
    override def findCenter(lightNeighbors: LightNeighbors): Light = {
      val grid = solveGrid(lightNeighbors)
      val n = grid.size
      assert(grid(0).size == n)
      grid(Pos(n / 2, n / 2))
    }
  }

  private val defaultOrients = Map(
    1 -> Pos(47, 30),
    2 -> Pos(29, 59),
    3 -> Pos(56, 35),
  )

  def findCoordinates(lightNeighbors: LightNeighbors, orients: Map[Light, Pos] = defaultOrients, i: Light = 2026): String = {
    val grid = solveGrid(lightNeighbors)
    val orient = orients.head
    (for {
      orientedGrid <- grid.orientations

      orientPos = orientedGrid.posOf(orient._1)
      offset = orient._2 - orientPos

      if orients.forall(orient => {
        val pos = orient._2 - offset
        orientedGrid.containsPos(pos) && orientedGrid(pos) == orient._1
      })

      offsetPos = orientedGrid.posOf(i) + offset
    } yield s"${offsetPos.x},${offsetPos.y}").head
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
