package eu.sim642.adventofcode2026

object Day8 {

  case class Input(seed: String, start: Long, length: Int)

  // TODO: move to library?
  def triangular(n: Long): Long = (n + 1) * n / 2

  //def triangularRoot(i: Int): Int = Math.sqrt(2 * i).floor.toInt
  def triangularRoot(i: Long): Long = ((Math.sqrt(8 * i + 1) - 1) / 2).ceil.toLong // TODO: why ceil?

  def findPassword(input: Input): String = {
    val Input(seed, start, length) = input

    def find(i: Long): Char = {
      if (i < seed.length)
        seed(i.toInt)
      else {
        val step = triangularRoot(i - seed.length + 1)
        val newI = step - 1 + (step - (i - seed.length - triangular(step - 1)) - 1)
        find(newI)
      }
    }

    Seq.tabulate(length)(i => find(start + i)).mkString
  }

  def findPassword2(input: Input): String =
    findPassword(input.copy(start = input.start + 100000000000000L))

  def parseInput(input: String): Input = input match {
    case s"Seed: $seed\nPassword start: $start\nPassword length: $length" =>
      Input(seed, start.toInt - 1, length.toInt)
  }

  lazy val input: String = scala.io.Source.fromInputStream(getClass.getResourceAsStream("day8.txt")).mkString.trim

  def main(args: Array[String]): Unit = {
    println(findPassword(parseInput(input)))
    println(findPassword2(parseInput(input)))
  }
}
