package eu.sim642.adventofcode2026

import eu.sim642.adventofcodelib.GridImplicits.*
import eu.sim642.adventofcodelib.box.Box
import eu.sim642.adventofcodelib.pos.Pos
import eu.sim642.adventofcodelib.{Grid, UnionFind}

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

  def findPossibleCells(traceDirection: Set[Pos], blockedDirection: Set[Pos]): Iterable[(Char, Set[Pos])] = { // TODO: precompute
    for {
      p@(cell, cellTraceDirections) <- traceDirections.view
      if cell != '#'
      if traceDirection.subsetOf(cellTraceDirections)
      if blockedDirection.intersect(cellTraceDirections).isEmpty
    } yield p
  }

  def findPossibleCells(grid: Grid[Char], pos: Pos): Iterable[(Char, Set[Pos])] = {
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
                possibleCells.head._1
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

  def connectTraces(grid: Grid[Char], poss: List[Pos], uf: UnionFind[Pos]): Option[Grid[Char]] = {
    //printGrid(grid)
    //println()

    poss match {
      case Nil => Some(grid)
      case pos :: newPoss =>
        (for {
          (cell, cellTraceDirections) <- findPossibleCells(grid, pos)
          traceNeighbors = cellTraceDirections.map(pos + _)
          if newPoss.isEmpty || !uf.sameRepr(traceNeighbors) // if sameRepr then would form (small) loop

          newGrid = grid.updatedGrid(pos, cell)
          newUf = updateUf(grid, pos, uf, traceNeighbors)
          // TODO: deduceTraces helps but should check loop sizes
          doneGrid <- connectTraces(newGrid, newPoss, newUf) // TODO: do deduceTraces or not?
        } yield doneGrid).headOption
    }
  }

  def updateUf(grid: Grid[Char], pos: Pos, uf: UnionFind[Pos], traceNeighbors: Set[Pos]): UnionFind[Pos] = {
    traceNeighbors
      .filter(grid(_) != '.')
      .foldLeft(uf)(_.unioned(pos, _))
  }

  def connectTraces(grid: Grid[Char]): Option[Grid[Char]] = {
    val allPoss = Box(Pos.zero, Pos(grid(0).size - 1, grid.size - 1)).iterator.toList
    val poss = allPoss.filter(grid(_) == '.')

    val uf = allPoss.foldLeft(new UnionFind(allPoss))({ case (uf, pos) =>
      grid(pos) match {
        case '.' | '#' => uf
        case cell =>
          val traceNeighbors = traceDirections(cell).map(pos + _)
          updateUf(grid, pos, uf, traceNeighbors)
      }
    })

    connectTraces(grid, poss, uf)
  }

  def connectedPrintTime(grid: Grid[Char]): Long = printTime(connectTraces(deduceTraces(grid)).get)

  def parseGrid(input: String): Grid[Char] = input.linesIterator.map(_.toVector).toVector

  lazy val input: String = scala.io.Source.fromInputStream(getClass.getResourceAsStream("day9.txt")).mkString.trim

  def main(args: Array[String]): Unit = {
    println(deducedPrintTime(parseGrid(input)))
    println(connectedPrintTime(parseGrid(input)))
  }
}
