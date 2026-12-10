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

  def findTraceBlockedDirections(grid: Grid[Char], pos: Pos): (Set[Pos], Set[Pos]) = {
    /*Pos.axisOffsets.toSet
      .flatMap { offset =>
        val newPos = pos + offset
        val newCell = if (grid.containsPos(newPos)) grid(newPos) else '#'
        if (newCell != '.') {
          if (traceDirections(newCell).contains(-offset))
            Some(Left(offset))
          else
            Some(Right(offset))
        }
        else
          None
      }
      .partitionMap(identity)*/

    // Use builders to avoid intermediate .toSet, and fuse flatMap and partitionMap.
    val traceDirection = Set.newBuilder[Pos]
    val blockedDirection = Set.newBuilder[Pos]
    for (offset <- Pos.axisOffsets) {
      val newPos = pos + offset
      val newCell = if (grid.containsPos(newPos)) grid(newPos) else '#'
      if (newCell != '.') {
        if (traceDirections(newCell).contains(-offset))
          traceDirection += offset
        else
          blockedDirection += offset
      }
    }
    (traceDirection.result(), blockedDirection.result())
  }

  def findPossibleCells(traceDirection: Set[Pos], blockedDirection: Set[Pos]): Iterable[Char] = { // TODO: precompute
    for {
      (cell, cellTraceDirections) <- traceDirections.view
      if cell != '#'
      if traceDirection.subsetOf(cellTraceDirections)
      if blockedDirection.intersect(cellTraceDirections).isEmpty
    } yield cell
  }

  def findPossibleCells(grid: Grid[Char], pos: Pos): Iterable[Char] = {
    val (traceDirection, blockedDirection) = findTraceBlockedDirections(grid, pos)
    findPossibleCells(traceDirection, blockedDirection)
  }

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

    val newGrid = {
      // TODO: use view for zipWithIndex?
      for ((row, y) <- grid.zipWithIndex)
        yield for ((cell, x) <- row.zipWithIndex)
          yield {
            if (cell == '.') {
              val pos = Pos(x, y)
              val possibleCells = findPossibleCells(grid, pos)
              if (possibleCells.sizeIs == 1)
                possibleCells.head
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

  def isLoop(grid: Grid[Char], pos: Pos): Boolean = {
    val graphSearch = new GraphSearch[Pos] with UnitNeighbors[Pos] {
      override val startNode: Pos = pos

      override def unitNeighbors(pos: Pos): IterableOnce[Pos] =
        traceDirections(grid(pos)).map(pos + _)

      override def isTargetNode(pos: Pos, dist: Int): Boolean = grid(pos) == '.' // stop when found end
    }

    BFS.search(graphSearch).target.isEmpty
  }

  def connectTraces(grid: Grid[Char], poss: List[Pos]): Option[Grid[Char]] = {
    //printGrid(grid)
    //println()

    poss match {
      case Nil => Some(grid)
      case pos :: newPoss =>
        (for {
          cell <- findPossibleCells(grid, pos)
          newGrid = grid.updatedGrid(pos, cell)

          if newPoss.isEmpty || !isLoop(newGrid, pos) // TODO: optimize loop check

          // TODO: deduceTraces helps but should check loop sizes
          doneGrid <- connectTraces(newGrid, newPoss) // TODO: do deduceTraces or not?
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
