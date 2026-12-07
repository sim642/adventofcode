package eu.sim642.adventofcode2026

import Day7.Instruction.*
import eu.sim642.adventofcodelib.GaussianElimination
import eu.sim642.adventofcodelib.IntegralImplicits.ExtraDivModIntegralOps
import eu.sim642.adventofcodelib.pos.Pos

object Day7 {

  type Location = String

  enum Instruction {
    case At(pos: Pos)
    case OffsetFrom(offset: Pos, location: Location)
    case Between(location1: Location, location2: Location)
  }

  type LocationInstructions = Seq[(Location, Instruction)] // contains duplicate keys for part 2!

  trait Solution {
    def makeFind(locationInstructions: LocationInstructions): Location => Pos

    def find(locationInstructions: LocationInstructions)(location: Location): String = {
      val Pos(x, y) = makeFind(locationInstructions)(location)
      s"$x,$y"
    }

    def findShovel(locationInstructions: LocationInstructions): String = find(locationInstructions)("SHOVEL")
    def findBarrel(locationInstructions: LocationInstructions): String = find(locationInstructions)("X")
  }

  /**
   * Solution, which finds the position top-down on demand.
   * Doesn't work for part 2.
   */
  object TopDownSolution extends Solution {
    override def makeFind(locationInstructions: LocationInstructions): Location => Pos = {
      val locationInstructionsMap = locationInstructions.toMap // TODO: drops duplicates

      // TODO: memoize?
      def find(location: Location): Pos = locationInstructionsMap(location) match {
        case At(pos) => pos
        case OffsetFrom(offset, location) => offset + find(location)
        case Between(location1, location2) =>
          val pos2 = find(location1) + find(location2)
          Pos(pos2.x / 2, pos2.y / 2)
      }

      find
    }
  }

  /**
   * Solution, which uses Gaussian elimination to find the position.
   * Works for part 2.
   */
  object GaussianEliminationSolution extends Solution {
    override def makeFind(locationInstructions: LocationInstructions): Location => Pos = {
      val locations = locationInstructions.flatMap({ case (location, instruction) =>
        val instructionLocations = instruction match {
          case At(_) => Seq.empty
          case OffsetFrom(_, location) => Seq(location)
          case Between(location1, location2) => Seq(location1, location2)
        }

        location +: instructionLocations
      }).toSet

      val locationIndices = locations.toSeq.zipWithIndex.toMap

      val zeroRow = Seq.fill(2 * locations.size)(0)

      val (a, b) = locationInstructions.flatMap({ case (location, instruction) =>
        val locationI = locationIndices(location)
        instruction match {
          case At(pos) =>
            Seq(
              (zeroRow.updated(2 * locationI,     1), pos.x),
              (zeroRow.updated(2 * locationI + 1, 1), pos.y),
            )
          case OffsetFrom(offset, location2) =>
            val location2I = locationIndices(location2)
            // location = offset + location2  ==>  location - location2 = offset
            Seq(
              (zeroRow.updated(2 * locationI,     1).updated(2 * location2I,     -1), offset.x),
              (zeroRow.updated(2 * locationI + 1, 1).updated(2 * location2I + 1, -1), offset.y),
            )
          case Between(location1, location2) =>
            val location1I = locationIndices(location1)
            val location2I = locationIndices(location2)
            // location = (location1 + location2) / 2  ==>  2*location = location1 + location2  ==>  2*location - location1 - location2 = 0
            Seq(
              (zeroRow.updated(2 * locationI,     2).updated(2 * location1I,     -1).updated(2 * location2I,     -1), 0),
              (zeroRow.updated(2 * locationI + 1, 2).updated(2 * location1I + 1, -1).updated(2 * location2I + 1, -1), 0),
            )
        }
      }).unzip
      val sol = GaussianElimination.solve(a, b).get

      def evaluateVar(dependentVar: Int): Option[Int] = { // TODO: extract to library?
        val i = sol.dependentVars.indexOf(dependentVar)
        assert(sol.freeGeneratorsTransposed(i).forall(_ == 0)) // dependentVar doesn't actually depend on any free vars
        sol.constGenerator(i) /! sol.dependentGenerator(i)
      }

      location => {
        val locationI = locationIndices(location)
        val x = evaluateVar(2 * locationI).get
        val y = evaluateVar(2 * locationI + 1).get
        Pos(x, y)
      }
    }
  }


  def parseInstruction(s: String): Instruction = s match {
    case s"at $x,$y" => At(Pos(x.toInt, y.toInt))
    case s"$x,$y from $location" => OffsetFrom(Pos(x.toInt, y.toInt), location)
    case s"between $location1 and $location2" => Between(location1, location2)
  }

  def parseLocationInstruction(s: String): (Location, Instruction) = s match {
    case s"$location is $instruction" => location -> parseInstruction(instruction)
  }

  def parseLocationInstructions(input: String): LocationInstructions = input.linesIterator.map(parseLocationInstruction).toSeq

  lazy val input: String = scala.io.Source.fromInputStream(getClass.getResourceAsStream("day7.txt")).mkString.trim

  def main(args: Array[String]): Unit = {
    println(TopDownSolution.findShovel(parseLocationInstructions(input)))
    println(GaussianEliminationSolution.findBarrel(parseLocationInstructions(input)))

    // part 2: -6774272,-7775744 - not right (didn't divide by dependentGenerator)
  }
}
