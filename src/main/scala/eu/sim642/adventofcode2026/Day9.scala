package eu.sim642.adventofcode2026

import eu.sim642.adventofcodelib.Grid
import eu.sim642.adventofcodelib.pos.Pos
import eu.sim642.adventofcodelib.GridImplicits.*
import eu.sim642.adventofcodelib.box.Box
import eu.sim642.adventofcodelib.graph.{BFS, GraphComponents, GraphSearch, GraphTraversal, UnitNeighbors}

import scala.annotation.tailrec

object Day9 {

  private val traceDirections = Map(
    '|' -> Set(Pos(0, -1), Pos(0, 1)),
    '-' -> Set(Pos(1, 0), Pos(-1, 0)),
    'L' -> Set(Pos(0, -1), Pos(1, 0)),
    'J' -> Set(Pos(0, -1), Pos(-1, 0)),
    '7' -> Set(Pos(0, 1), Pos(-1, 0)),
    'F' -> Set(Pos(0, 1), Pos(1, 0)),
    '#' -> Set.empty[Pos],
  )

  def printGrid(grid: Grid[Char]): Unit = {
    for (row <- grid) {
      for (cell <- row)
        print(cell)
      println()
    }
  }

  @tailrec
  def deduceTraces(grid: Grid[Char]): Grid[Char] = {

    //printGrid(grid)
    //println()

    def get(pos: Pos): Char = if (grid.containsPos(pos)) grid(pos) else '#'

    val newGrid = {
      // TODO: use view for zipWithIndex?
      for ((row, y) <- grid.zipWithIndex)
        yield for ((cell, x) <- row.zipWithIndex)
          yield {
            if (cell == '.') {
              val pos = Pos(x, y)
              /*val left = get(pos + Pos(-1, 0))
              val right = get(pos + Pos(1, 0))
              val up = get(pos + Pos(0, -1))
              val down = get(pos + Pos(0, 1))
              (left, up, right, down) match {
                case ('#'|'|'|'7'|'J', '#'|'-'|'L'|'J', _, _) => 'F'
                case (_, '#'|'-'|'L'|'J', '#'|'|'|'F'|'L', _) => '7'
                case (_, _, '#'|'|'|'F'|'L', '#'|'-'|'F'|'7') => 'J'
                case ( '#'|'|'|'7'|'J', _, _, '#'|'-'|'F'|'7') => 'L'
                case ( '#'|'|'|'7'|'J', _, '#'|'|'|'F'|'L', _) => '|'
                case (_, '#'|'-'|'L'|'J', _, '#'|'-'|'F'|'7') => '-'

                case (_, _, '-'|'7'|'J', '|'|'L'|'J') => 'F'
                case ('-'|'F'|'L', _, _, '|'|'L'|'J') => '7'
                case ('-'|'F'|'L', '|'|'F'|'7', _, _) => 'J'
                case (_, '|'|'F'|'7', '-'|'7'|'J', _) => 'L'
                case (_, '|'|'F'|'7', _, '|'|'L'|'J') => '|'
                case ('-'|'F'|'L', _, '-'|'7'|'J', _) => '-'

                case _ => '.'
              }*/
              val traceDirection = for {
                offset <- Pos.axisOffsets.toSet
                newPos = pos + offset
                if grid.containsPos(newPos)
                newCell = grid(newPos)
                //if traceDirections.contains(newCell)
                if newCell != '.'
                if traceDirections(newCell).contains(-offset)
              } yield offset

              val blockedDirection = for {
                offset <- Pos.axisOffsets.toSet
                newPos = pos + offset
                newCell = if (grid.containsPos(newPos)) grid(newPos) else '#'
                if newCell != '.'
                if !traceDirections(newCell).contains(-offset)
              } yield offset

              if (traceDirection.size == 2)
                traceDirections.find(_._2 == traceDirection).get._1
              else if (blockedDirection.size == 2)
                traceDirections.find(_._2 == Pos.axisOffsets.toSet -- blockedDirection).get._1
              else
                '.'
            }
            else
              cell
          }
    }

    if (grid == newGrid)
      grid
    else
      deduceTraces(newGrid)
  }

  def printTime(grid: Grid[Char]): Long = {
    val height = grid.size
    (for {
      (row, y) <- grid.view.zipWithIndex
      (cell, x) <- row.view.zipWithIndex
      cellTime = cell match {
        case '|' => 2
        case '-' => 3
        case 'F' => 5
        case '7' => 7
        case 'L' => 11
        case 'J' => 13
        case _ => 0
      }
    } yield cellTime * (1L + y + 1000 * x)).sum
  }

  def deducedPrintTime(grid: Grid[Char]): Long = printTime(deduceTraces(grid))

  def isSingleLoop(grid: Grid[Char]): Boolean = {
    val graphTraversal = new GraphTraversal[Pos] with UnitNeighbors[Pos] {
      override val startNode: Pos = Pos.zero // TODO: check if not #

      override def unitNeighbors(pos: Pos): IterableOnce[Pos] = {
        for {
          offset <- traceDirections(grid(pos))
          newPos = pos + offset
        } yield newPos
      }
    }

    BFS.traverse(graphTraversal).nodes.size == grid.countGrid(_ != '#')
  }

  def findLoopSize(grid: Grid[Char], pos: Pos): Option[Int] = {
    val graphSearch = new GraphSearch[Pos] with UnitNeighbors[Pos] {
      override val startNode: Pos = pos // TODO: check if not #

      override def unitNeighbors(pos: Pos): IterableOnce[Pos] = {
        for {
          offset <- traceDirections(grid(pos))
          newPos = pos + offset
        } yield newPos
      }

      override def isTargetNode(node: Pos, dist: Int): Boolean = grid(node) == '.'
    }

    //.nodes.size == grid.countGrid(_ != '#')
    val r = BFS.search(graphSearch)
    r.target match {
      case None => Some(r.nodes.size)
      case Some(_) => None
    }
  }

  def connectTraces(grid: Grid[Char], poss: List[Pos]): Option[Grid[Char]] = {
    //printGrid(grid)
    //println()

    if (poss.isEmpty)
      Some(grid).filter(isSingleLoop)
    else {
      val pos = poss.head
      //printGrid(grid)
      //println(pos)
      val traceDirection = for {
        offset <- Pos.axisOffsets.toSet
        newPos = pos + offset
        if grid.containsPos(newPos)
        newCell = grid(newPos)
        //if traceDirections.contains(newCell)
        if newCell != '.'
        if traceDirections(newCell).contains(-offset)
      } yield offset

      val blockedDirection = for {
        offset <- Pos.axisOffsets.toSet
        newPos = pos + offset
        newCell = if (grid.containsPos(newPos)) grid(newPos) else '#'
        if newCell != '.'
        if !traceDirections(newCell).contains(-offset)
      } yield offset

      /*val graphComponents = new GraphComponents[Pos] {
        override def nodes: IterableOnce[Pos] = {
          for {
            (row, y) <- grid.view.zipWithIndex
            (cell, x) <- row.view.zipWithIndex
            if cell != '.' && cell != '#'
          } yield Pos(x, y)
        }

        override def unitNeighbors(pos: Pos): IterableOnce[Pos] = {
          for {
            offset <- traceDirections(grid(pos))
            newPos = pos + offset
          } yield newPos
        }
      }

      val components = BFS.components(graphComponents)*/

      (for {
        (cell, cellTraceDirections) <- traceDirections.view
        if cell != '#'
        if traceDirection.subsetOf(cellTraceDirections)
        if blockedDirection.intersect(cellTraceDirections).isEmpty
        newGrid = grid.updatedGrid(pos, cell)

        loopSize = findLoopSize(newGrid, pos)
        if loopSize.forall(s => s == newGrid.countGrid(_ != '#')) // TODO: optimize size check

        // TODO: deduceTraces helps but should check loop sizes
        doneGrid <- connectTraces(newGrid, poss.tail) // TODO: do deduceTraces or not?
      } yield doneGrid).headOption
    }
  }

  def connectTraces(grid: Grid[Char]): Option[Grid[Char]] = {
    val poss = for {
      pos <- Box(Pos.zero, Pos(grid(0).size - 1, grid.size - 1)).iterator
      if grid(pos) == '.'
    } yield pos
    connectTraces(grid, poss.toList)
  }

  def connectedPrintTime(grid: Grid[Char]): Long = printTime(connectTraces(deduceTraces(grid)).get)

  def parseGrid(input: String): Grid[Char] = input.linesIterator.map(_.toVector).toVector

  lazy val input: String = scala.io.Source.fromInputStream(getClass.getResourceAsStream("day9.txt")).mkString.trim

  def main(args: Array[String]): Unit = {
    println(deducedPrintTime(parseGrid(input)))
    println(connectedPrintTime(parseGrid(input)))
  }
}
