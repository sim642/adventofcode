package eu.sim642.adventofcode2026

import eu.sim642.adventofcodelib.graph.*

import scala.collection.SeqView

object Day6 {

  type Light = Int

  def findCenter(lights: Seq[(Light, Light)]): Light = {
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

  def parseLine(s: String): SeqView[(Light, Light)] = s match {
    case s"$x-$ys" =>
      val xInt = x.toInt
      ys.split(',').view.map(y => (xInt, y.toInt))
  }

  def parseLights(input: String): Seq[(Light, Light)] = input.linesIterator.flatMap(parseLine).toSeq

  lazy val input: String = scala.io.Source.fromInputStream(getClass.getResourceAsStream("day6.txt")).mkString.trim

  def main(args: Array[String]): Unit = {
    println(findCenter(parseLights(input)))
  }
}
