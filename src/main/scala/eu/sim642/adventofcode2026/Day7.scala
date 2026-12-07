package eu.sim642.adventofcode2026

import Day7.Instruction.*
import eu.sim642.adventofcodelib.pos.Pos

object Day7 {

  type Location = String

  enum Instruction {
    case At(pos: Pos)
    case OffsetFrom(offset: Pos, location: Location)
    case Between(location1: Location, location2: Location)
  }

  type LocationInstructions = Map[Location, Instruction]

  def findShovel(locationInstructions: LocationInstructions): String = {

    // TODO: memoize?
    def find(location: Location): Pos = locationInstructions(location) match {
      case At(pos) => pos
      case OffsetFrom(offset, location) => offset + find(location)
      case Between(location1, location2) =>
        val pos2 = find(location1) + find(location2)
        Pos(pos2.x / 2, pos2.y / 2)
    }

    val pos = find("SHOVEL")
    s"${pos.x},${pos.y}"
  }


  def parseInstruction(s: String): Instruction = s match {
    case s"at $x,$y" => At(Pos(x.toInt, y.toInt))
    case s"$x,$y from $location" => OffsetFrom(Pos(x.toInt, y.toInt), location)
    case s"between $location1 and $location2" => Between(location1, location2)
  }

  def parseLocationInstruction(s: String): (Location, Instruction) = s match {
    case s"$location is $instruction" => location -> parseInstruction(instruction)
  }

  def parseLocationInstructions(input: String): LocationInstructions = input.linesIterator.map(parseLocationInstruction).toMap

  lazy val input: String = scala.io.Source.fromInputStream(getClass.getResourceAsStream("day7.txt")).mkString.trim

  def main(args: Array[String]): Unit = {
    println(findShovel(parseLocationInstructions(input)))
  }
}
