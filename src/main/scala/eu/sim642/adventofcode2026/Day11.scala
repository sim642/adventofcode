package eu.sim642.adventofcode2026

import Day11.Instruction.*
import Day11.Conditional.*
import eu.sim642.adventofcode2016.Day20.{Interval, mergeIntervals}

object Day11 {

  enum Instruction {
    case AccAdd(x: Long)
    case SubAcc(x: Long)
  }

  enum Conditional {
    case AccLt(y: Long)
    case AccGt(y: Long)
  }

  case class FullInstruction(instruction: Instruction, conditional: Option[Conditional])

  def run(fullInstruction: FullInstruction, acc: Long): Long = {
    val conditionalValue = fullInstruction.conditional match {
      case None => true
      case Some(AccLt(y)) => acc < y
      case Some(AccGt(y)) => acc > y
    }
    if (conditionalValue) {
      fullInstruction.instruction match {
        case AccAdd(x) => acc + x
        case SubAcc(x) => x - acc
      }
    }
    else
      acc
  }

  def run(fullInstructions: Seq[FullInstruction], acc: Long = 2026): Long =
    fullInstructions.foldLeft(acc)((acc, instruction) => run(instruction, acc))

  trait Part2Solution {
    def count(fullInstructions: Seq[FullInstruction], target: Long = 2026): Long
  }

  /*for (i <- 400 to 500) {
    fullInstructions.scanLeft(i.toLong)((acc, instruction) => run(instruction, acc)).zipWithIndex.tapEach((acc, i) => print(s"N${acc}_$i -> "))
    println("DONE;")
  }*/

  object BackwardSetPart2Solution extends Part2Solution {
    override def count(fullInstructions: Seq[FullInstruction], target: Long): Long = {
      val all = fullInstructions.reverse.foldLeft(Set(target))({ case (targets, instruction) =>
        //println(targets)
        //println(instruction)
        targets.flatMap(target => {
          instruction match {
            case FullInstruction(AccAdd(x), None) => Seq(target - x)
            case FullInstruction(SubAcc(x), None) => Seq(x - target)
            case FullInstruction(AccAdd(x), Some(AccLt(y))) =>
              Seq(target - x).filter(_ < y) ++ Seq(target).filterNot(_ < y)
            case FullInstruction(SubAcc(x), Some(AccLt(y))) =>
              Seq(x - target).filter(_ < y) ++ Seq(target).filterNot(_ < y)
            case FullInstruction(AccAdd(x), Some(AccGt(y))) =>
              Seq(target - x).filter(_ > y) ++ Seq(target).filterNot(_ > y)
            case FullInstruction(SubAcc(x), Some(AccGt(y))) =>
              Seq(x - target).filter(_ > y) ++ Seq(target).filterNot(_ > y)
            //case _ => ???
          }
        })
      })

      //println(all)

      all.size
    }
  }

  object BackwardIntervalPart2Solution extends Part2Solution {
    override def count(fullInstructions: Seq[FullInstruction], target: Long): Long = {
      extension (interval: Interval) {
        infix def +(other: Long): Interval = Interval(interval.min + other, interval.max + other)
        def neg: Interval = Interval(-interval.max, -interval.min)

        def filterLt(y: Long): Option[Interval] = {
          if (interval.max < y)
            Some(interval)
          else if (!(interval.min < y))
            None
          else
            Some(Interval(interval.min, y - 1))
        }
        def filterGe(y: Long): Option[Interval] = {
          if (interval.min >= y)
            Some(interval)
          else if (!(interval.max >= y))
            None
          else
            Some(Interval(y, interval.max))
        }
      }

      val all = fullInstructions.reverse.foldLeft(Seq(Interval(2026, 2026)))({ case (targets, instruction) =>
        //println(targets)
        //println(instruction)
        val intervals = targets.flatMap(target => {
          instruction match {
            case FullInstruction(AccAdd(x), None) => Seq(target + (-x))
            case FullInstruction(SubAcc(x), None) => Seq(target.neg + x)
            case FullInstruction(AccAdd(x), Some(AccLt(y))) =>
              Seq(target + (-x)).flatMap(_.filterLt(y)) ++ Seq(target).flatMap(_.filterGe(y))
            case FullInstruction(SubAcc(x), Some(AccLt(y))) =>
              Seq(target.neg + x).flatMap(_.filterLt(y)) ++ Seq(target).flatMap(_.filterGe(y))
            case FullInstruction(AccAdd(x), Some(AccGt(y))) =>
              Seq(target + (-x)).flatMap(_.filterGe(y + 1)) ++ Seq(target).flatMap(_.filterLt(y + 1))
            case FullInstruction(SubAcc(x), Some(AccGt(y))) =>
              Seq(target.neg + x).flatMap(_.filterGe(y + 1)) ++ Seq(target).flatMap(_.filterLt(y + 1))
          }
        })
        mergeIntervals(intervals)
      })

      //println(all)

      all.map(_.size).sum
    }
  }

  // TODO: try forward (open?) intervals solution

  def parseConditional(s: String): Conditional = s match {
    case s"acc < $y" => AccLt(y.toLong)
    case s"acc > $y" => AccGt(y.toLong)
  }

  def parseInstruction(s: String): Instruction = s match {
    case s"acc + $x" => AccAdd(x.toLong)
    case s"$x - acc" => SubAcc(x.toLong)
  }

  def parseFullInstruction(s: String): FullInstruction = s match {
    case s"acc = $instructionStr if $conditionalStr" => FullInstruction(parseInstruction(instructionStr), Some(parseConditional(conditionalStr)))
    case s"acc = $instructionStr" => FullInstruction(parseInstruction(instructionStr), None)
  }

  def parseFullInstructions(input: String): Seq[FullInstruction] = input.linesIterator.map(parseFullInstruction).toSeq

  lazy val input: String = scala.io.Source.fromInputStream(getClass.getResourceAsStream("day11.txt")).mkString.trim

  def main(args: Array[String]): Unit = {
    println(run(parseFullInstructions(input)))
    println(BackwardIntervalPart2Solution.count(parseFullInstructions(input)))
  }
}
