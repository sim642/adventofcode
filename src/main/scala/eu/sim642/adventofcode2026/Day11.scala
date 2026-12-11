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
    def execBackward(fullInstruction: FullInstruction, target: Long): Seq[Long] = {
      val value = fullInstruction.instruction match {
        case AccAdd(x) => target - x
        case SubAcc(x) => x - target
      }
      fullInstruction.conditional match {
        case None => Seq(value)
        case Some(AccLt(y)) => Seq(value).filter(_ < y) ++ Seq(target).filterNot(_ < y)
        case Some(AccGt(y)) => Seq(value).filter(_ > y) ++ Seq(target).filterNot(_ > y)
      }
    }

    override def count(fullInstructions: Seq[FullInstruction], target: Long): Long = {
      val all = fullInstructions.foldRight(Set(target))({ case (instruction, targets) =>
        targets.flatMap(execBackward(instruction, _))
      })

      all.size
    }
  }

  object BackwardIntervalPart2Solution extends Part2Solution {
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

    def conditionalFilters(fullInstruction: FullInstruction): (Interval => Option[Interval], Interval => Option[Interval]) = {
      fullInstruction.conditional match {
        case None => (Some(_), _ => None)
        case Some(AccLt(y)) => (_.filterLt(y), _.filterGe(y))
        case Some(AccGt(y)) => (_.filterGe(y + 1), _.filterLt(y + 1))
      }
    }

    def execBackward(fullInstruction: FullInstruction, target: Interval): Seq[Interval] = {
      val value = fullInstruction.instruction match {
        case AccAdd(x) => target + (-x)
        case SubAcc(x) => target.neg + x
      }
      val (cond, condNot) = conditionalFilters(fullInstruction)
      Seq(value).flatMap(cond) ++ Seq(target).flatMap(condNot)
    }

    override def count(fullInstructions: Seq[FullInstruction], target: Long): Long = {
      val all = fullInstructions.foldRight(Seq(Interval(2026, 2026)))({ case (instruction, targets) =>
        val intervals = targets.flatMap(execBackward(instruction, _))
        mergeIntervals(intervals)
      })

      all.map(_.size).sum
    }
  }

  object ForwardIntervalPart2Solution extends Part2Solution {
    import BackwardIntervalPart2Solution._

    def exec(fullInstruction: FullInstruction, target: Interval): Seq[Interval] = {
      val i = target
      val (cond, condNot) = conditionalFilters(fullInstruction)
      val value = cond(i).map(i => fullInstruction.instruction match {
        case AccAdd(x) => i + x
        case SubAcc(x) => i.neg + x
      })
      Seq(value, condNot(i)).flatten
    }

    override def count(fullInstructions: Seq[FullInstruction], target: Long): Long = {
      // TODO: don't hardcode bounds which are big enough but not too big to overflow
      val all = fullInstructions.foldLeft(Map(Interval(-71796326612712L, 149288367527273L) -> 1L))({ case (accs, instruction) =>
        accs.view.flatMap(p => exec(instruction, p._1).map(_ -> p._2)).groupMapReduce(_._1)(_._2)(_ + _)
      })

      all.filter(_._1.contains(target)).values.sum
    }
  }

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
