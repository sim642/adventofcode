package eu.sim642.adventofcode2026

import Day5.Button.*
import eu.sim642.adventofcodelib.graph.{BFS, GraphSearch, GraphTraversal, SimultaneousBFS, UnitNeighbors}

object Day5 {

  enum Button {
    case Num(a: Int)
    case Mul(a: Int)
    case Div(a: Int)
    case Replace(a: Int, b: Int)
    case Oct
    case Bksp
  }

  def pressButton(n: Int, button: Button): Int = {
    button match {
      case Num(a) => 10 * n + a // TODO: assuming a is single digit
      case Mul(a) => n * a
      case Div(a) => n / a
      case Replace(a, b) => n.toString.replace(a.toString, b.toString).toInt
      case Oct => n.toOctalString.toInt
      case Bksp => n / 10
    }
  }

  trait Part {
    def sumReachable(buttons: Seq[Button]): Int
  }

  object Part1 extends Part {
    override def sumReachable(buttons: Seq[Button]): Int = {

      val graphSearch = new GraphSearch[Int] with UnitNeighbors[Int] {
        override val startNode: Int = 0

        override def unitNeighbors(n: Int): IterableOnce[Int] = buttons.map(pressButton(n, _))

        override def isTargetNode(n: Int, dist: Int): Boolean = dist == 3
      }

      SimultaneousBFS.search(graphSearch).nodes.sum
    }
  }

  object Part2 extends Part {
    override def sumReachable(buttons: Seq[Button]): Int = {

      val graphTraversal = new GraphTraversal[Int] with UnitNeighbors[Int] {
        override val startNode: Int = 0

        override def unitNeighbors(n: Int): IterableOnce[Int] =
          buttons.map(pressButton(n, _)).filter(_ <= 9999)
      }

      BFS.traverse(graphTraversal).nodes.sum
    }
  }

  def parseButton(s: String): Button = s match {
    case "[oct]" => Oct
    case "[bksp]" => Bksp
    case s"[*$a]" => Mul(a.toInt)
    case s"[/$a]" => Div(a.toInt)
    case s"[$a->$b]" => Replace(a.toInt, b.toInt)
    case s"[$a]" => Num(a.toInt)
  }

  def parseButtons(input: String): Seq[Button] = input.split(" ").toSeq.map(parseButton)

  lazy val input: String = scala.io.Source.fromInputStream(getClass.getResourceAsStream("day5.txt")).mkString.trim

  def main(args: Array[String]): Unit = {
    println(Part1.sumReachable(parseButtons(input)))
    println(Part2.sumReachable(parseButtons(input)))
  }
}
