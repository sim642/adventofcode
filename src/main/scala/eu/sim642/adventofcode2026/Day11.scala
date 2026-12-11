package eu.sim642.adventofcode2026

import Day11.Instruction.*
import Day11.Condition.*
import eu.sim642.adventofcode2016.Day20.{Interval, mergeIntervals}

object Day11 {

  enum Instruction {
    case AccAdd(x: Long)
    case SubAcc(x: Long)
  }

  enum Condition {
    case AccLt(y: Long)
    case AccGt(y: Long)
  }

  case class ConditionalInstruction(instruction: Instruction, condition: Option[Condition])

  def exec(conditionalInstruction: ConditionalInstruction, acc: Long): Long = {
    val condition = conditionalInstruction.condition match {
      case None => true
      case Some(AccLt(y)) => acc < y
      case Some(AccGt(y)) => acc > y
    }
    if (condition) {
      conditionalInstruction.instruction match {
        case AccAdd(x) => acc + x
        case SubAcc(x) => x - acc
      }
    }
    else
      acc
  }

  def exec(conditionalInstructions: Seq[ConditionalInstruction], acc: Long = 2026): Long =
    conditionalInstructions.foldLeft(acc)((acc, instruction) => exec(instruction, acc))


  trait Part2Solution {
    def countAccs(conditionalInstructions: Seq[ConditionalInstruction], target: Long = 2026): Long
  }

  object BackwardSetPart2Solution extends Part2Solution {
    def execBackward(conditionalInstruction: ConditionalInstruction, target: Long): Iterable[Long] = {
      val acc = conditionalInstruction.instruction match {
        case AccAdd(x) => target - x
        case SubAcc(x) => x - target
      }
      conditionalInstruction.condition match {
        case None => Some(acc)
        case Some(AccLt(y)) => Some(acc).filter(_ < y) ++ Some(target).filterNot(_ < y)
        case Some(AccGt(y)) => Some(acc).filter(_ > y) ++ Some(target).filterNot(_ > y)
      }
    }

    def execBackward(conditionalInstructions: Seq[ConditionalInstruction], target: Long): Set[Long] = {
      conditionalInstructions.foldRight(Set(target))({ case (instruction, targets) =>
        targets.flatMap(execBackward(instruction, _))
      })
    }

    override def countAccs(conditionalInstructions: Seq[ConditionalInstruction], target: Long): Long = {
      val accs = execBackward(conditionalInstructions, target)
      accs.size
    }
  }

  extension (interval: Interval) {
    def +(x: Long): Interval = Interval(interval.min + x, interval.max + x)
    def unary_- : Interval = Interval(-interval.max, -interval.min)

    def filterLt(y: Long): Option[Interval] = {
      if (interval.min < y)
        Some(Interval(interval.min, interval.max min (y - 1)))
      else
        None
    }

    def filterGe(y: Long): Option[Interval] = {
      if (y <= interval.max)
        Some(Interval(interval.min max y, interval.max))
      else
        None
    }
  }

  def conditionFilters(condition: Option[Condition]): (Interval => Option[Interval], Interval => Option[Interval]) = {
    condition match {
      case None => (Some(_), _ => None)
      case Some(AccLt(y)) => (_.filterLt(y), _.filterGe(y))
      case Some(AccGt(y)) => (_.filterGe(y + 1), _.filterLt(y + 1))
    }
  }

  object BackwardIntervalPart2Solution extends Part2Solution {
    def execBackward(conditionalInstruction: ConditionalInstruction, target: Interval): Iterable[Interval] = {
      val (conditionTrue, conditionFalse) = conditionFilters(conditionalInstruction.condition)
      val acc = conditionalInstruction.instruction match {
        case AccAdd(x) => target + (-x)
        case SubAcc(x) => -target + x
      }
      conditionTrue(acc) ++ conditionFalse(target)
    }

    def execBackward(conditionalInstructions: Seq[ConditionalInstruction], target: Interval): Seq[Interval] = {
      conditionalInstructions.foldRight(Seq(target))({ case (instruction, targets) =>
        mergeIntervals(targets.flatMap(execBackward(instruction, _)))
      })
    }

    override def countAccs(conditionalInstructions: Seq[ConditionalInstruction], target: Long): Long = {
      val accs = execBackward(conditionalInstructions, Interval(target, target))
      accs.map(_.size).sum
    }
  }

  object ForwardIntervalPart2Solution extends Part2Solution {
    def exec(conditionalInstruction: ConditionalInstruction, acc: Interval): Iterable[Interval] = {
      val (conditionTrue, conditionFalse) = conditionFilters(conditionalInstruction.condition)
      val newAcc = conditionTrue(acc).map(acc => conditionalInstruction.instruction match {
        case AccAdd(x) => acc + x
        case SubAcc(x) => -acc + x
      })
      newAcc ++ conditionFalse(acc)
    }

    def execCounts(conditionalInstructions: Seq[ConditionalInstruction], acc: Interval): Map[Interval, Long] = {
      conditionalInstructions.foldLeft(Map(acc -> 1L))({ case (accCounts, instruction) =>
        accCounts.view
          .flatMap((acc, count) => exec(instruction, acc).map(_ -> count))
          .groupMapReduce(_._1)(_._2)(_ + _)
      })
    }

    override def countAccs(conditionalInstructions: Seq[ConditionalInstruction], target: Long): Long = {
      // TODO: don't hardcode bounds which are big enough but not too big to overflow
      val accCounts = execCounts(conditionalInstructions, Interval(-71796326612712L, 149288367527273L))
      accCounts.filter(_._1.contains(target)).values.sum
    }
  }


  def parseCondition(s: String): Condition = s match {
    case s"acc < $y" => AccLt(y.toLong)
    case s"acc > $y" => AccGt(y.toLong)
  }

  def parseInstruction(s: String): Instruction = s match {
    case s"acc + $x" => AccAdd(x.toLong)
    case s"$x - acc" => SubAcc(x.toLong)
  }

  def parseConditionalInstruction(s: String): ConditionalInstruction = s match {
    case s"acc = $instructionStr if $conditionStr" => ConditionalInstruction(parseInstruction(instructionStr), Some(parseCondition(conditionStr)))
    case s"acc = $instructionStr" => ConditionalInstruction(parseInstruction(instructionStr), None)
  }

  def parseFullInstructions(input: String): Seq[ConditionalInstruction] = input.linesIterator.map(parseConditionalInstruction).toSeq

  lazy val input: String = scala.io.Source.fromInputStream(getClass.getResourceAsStream("day11.txt")).mkString.trim

  def main(args: Array[String]): Unit = {
    println(exec(parseFullInstructions(input)))
    println(BackwardIntervalPart2Solution.countAccs(parseFullInstructions(input)))
  }
}
