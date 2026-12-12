package eu.sim642.adventofcode2026

import eu.sim642.adventofcodelib.Grid
import eu.sim642.adventofcodelib.GridImplicits.*
import eu.sim642.adventofcodelib.graph.{BFS, Dijkstra, GraphTraversal, UnitNeighbors}
import eu.sim642.adventofcodelib.pos.Pos

import scala.annotation.tailrec
import scala.collection.mutable

object Day12 {

  type RoomName = Char

  case class Room(recursive: Grid[RoomName], mundane: Grid[Boolean])

  type Rooms = Map[RoomName, Room]

  trait Solution {
    def fewestSteps(rooms: Rooms, depth: Int = 1 + 8): Long
  }

  trait LongGraphTraversal[A] {
    val startNode: A
    def neighbors(node: A): IterableOnce[(A, Long)]
  }

  // copied from Dijkstra
  def longDijkstraTraverse[A](graphTraversal: LongGraphTraversal[A]): collection.Map[A, Long] = {
    val visitedDistance: mutable.Map[A, Long] = mutable.Map.empty
    val toVisit: mutable.PriorityQueue[(Long, A)] = mutable.PriorityQueue.empty(using Ordering.by(-_._1))

    def enqueue(node: A, dist: Long): Unit = {
      toVisit.enqueue((dist, node))
    }

    enqueue(graphTraversal.startNode, 0)

    while (toVisit.nonEmpty) {
      val (dist, node) = toVisit.dequeue()
      if (!visitedDistance.contains(node)) {
        visitedDistance(node) = dist

        def goNeighbor(newNode: A, distDelta: Long): Unit = {
          if (!visitedDistance.contains(newNode)) { // avoids some unnecessary queue duplication but not all
            val newDist = dist + distDelta
            enqueue(newNode, newDist)
          }
        }

        graphTraversal.neighbors(node).iterator.foreach(goNeighbor.tupled)
      }
    }

    visitedDistance
  }

  object GeneralSolution extends Solution {
    def makeEdgeDists(rooms: Rooms): (RoomName, List[Pos]) => Map[List[Pos], Long] = {
      val memo = mutable.Map.empty[(RoomName, List[Pos]), Map[List[Pos], Long]]

      def edgeDists(roomName: RoomName, poss: List[Pos]): Map[List[Pos], Long] = memo.getOrElseUpdate((roomName, poss), {
        //println((roomName, poss))
        if (poss.size == 1) {
          val pos = poss.head
          val grid = rooms(roomName).mundane
          if (grid(pos))
            Map.empty
          else {
            val graphTraversal = new GraphTraversal[Pos] with UnitNeighbors[Pos] {
              override val startNode: Pos = pos

              override def unitNeighbors(pos: Pos): IterableOnce[Pos] =
                Pos.axisOffsets.map(pos + _).filter(grid.containsPos).filter(!grid(_))
            }

            val width = grid(0).size
            val height = grid.size

            val r = BFS.traverse(graphTraversal)
              .distances
              .view
              .filterKeys(newPos => (newPos.x == 0 || newPos.x == width - 1 || newPos.y == 0 || newPos.y == height - 1) && newPos != pos)
              .map((newPos, dist) => List(newPos) -> dist.toLong)
              .toMap
            //println(r)
            r
          }
        }
        else {
          val grid = rooms(roomName).recursive
          val width = grid(0).size
          val height = grid.size

          val graphTraversal = new LongGraphTraversal[List[Pos]] {
            override val startNode: List[Pos] = poss

            override def neighbors(poss: List[Pos]): IterableOnce[(List[Pos], Long)] = {
              val pos = poss.head
              val distsInner = edgeDists(grid(pos), poss.tail).map((newPoss, dist) => (pos :: newPoss) -> dist)
              val distsOuter =
                Seq(
                  Pos(-1, 0) -> (poss.tail.forall(_.x == 0), poss.tail.map(p => Pos(width - 1, p.y))),
                  Pos(1, 0) -> (poss.tail.forall(_.x == width - 1), poss.tail.map(p => Pos(0, p.y))),
                  Pos(0, -1) -> (poss.tail.forall(_.y == 0), poss.tail.map(p => Pos(p.x, height - 1))),
                  Pos(0, 1) -> (poss.tail.forall(_.y == height - 1), poss.tail.map(p => Pos(p.x, 0))),
                )
                  .map(p => (pos + p._1, p._2))
                  .filter(p => grid.containsPos(p._1))
                  .filter(_._2._1)
                  .map(p => (p._1 :: p._2._2) -> 1L)
                  .toMap
              distsInner ++ distsOuter
            }
          }

          val r = longDijkstraTraverse(graphTraversal)
            .view
            .filterKeys(newPos => (newPos.forall(_.x == 0) || newPos.forall(_.x == width - 1) || newPos.forall(_.y == 0) || newPos.forall(_.y == height - 1)) && newPos != poss)
            .map(p => p._1 -> p._2.toLong)
            .toMap
          //println(r)
          r
        }
      })

      edgeDists
    }

    override def fewestSteps(rooms: Rooms, depth: Int): Long = {
      val edgeDists = makeEdgeDists(rooms)

      val width = rooms.head._2.mundane(0).size
      val height = rooms.head._2.mundane.size

      def helper(depth: Int, acc: List[Pos]): Option[Long] = {
        if (depth < 0) {
          val acc2 = acc.reverse // TODO: no need to actually reverse?
          println(acc2)
          edgeDists('T', acc2)
            .view
            .filterKeys(_.forall(_.x == width - 1))
            .values
            .minOption
        }
        else {
          (0 until height)
          .map(y => Pos(0, y) :: acc)
          .flatMap(helper(depth - 1, _))
          .minOption
        }
      }

      helper(depth, Nil).get
    }
  }

  object GeneralMiddleStartSolution extends Solution {
    override def fewestSteps(rooms: Rooms, depth: Int): Long = {
      val edgeDists = GeneralSolution.makeEdgeDists(rooms)

      val width = rooms.head._2.mundane(0).size
      val height = rooms.head._2.mundane.size

      val poss = List.fill(depth + 1)(Pos(0, height / 2)) // TODO: assuming exact middle!
      edgeDists('T', poss)
        .view
        .filterKeys(_.forall(_.x == width - 1))
        .values
        .min
    }
  }

  object MiddleOnlySolution extends Solution {
    def makeEdgeDists(rooms: Rooms): (RoomName, Int, Pos) => Map[Pos, Long] = {
      val memo = mutable.Map.empty[(RoomName, Int, Pos), Map[Pos, Long]]

      def edgeDists(roomName: RoomName, depth: Int, dir: Pos): Map[Pos, Long] = memo.getOrElseUpdate((roomName, depth, dir), {
        //println((roomName, depth, dir))
        if (depth == 1) {
          val grid = rooms(roomName).mundane
          val width = grid(0).size
          val height = grid.size

          def dirPos(dir: Pos): Pos = {
            dir match {
              case Pos(-1, 0) => Pos(0, height / 2)
              case Pos(1, 0) => Pos(width - 1, height / 2)
              case Pos(0, -1) => Pos(width / 2, 0)
              case Pos(0, 1) => Pos(width / 2, height - 1)
            }
          }

          val pos = dirPos(dir)

          if (grid(pos))
            assert(false)
          else {
            val graphTraversal = new GraphTraversal[Pos] with UnitNeighbors[Pos] {
              override val startNode: Pos = pos

              override def unitNeighbors(pos: Pos): IterableOnce[Pos] =
                Pos.axisOffsets.map(pos + _).filter(grid.containsPos).filter(!grid(_))
            }

            val distances = BFS.traverse(graphTraversal).distances
            val r = Pos.axisOffsets.view
              .filter(_ != dir)
              .flatMap(p => distances.get(dirPos(p)).map(p -> _.toLong))
              .toMap
            //println(r)
            r
          }
        }
        else {
          val grid = rooms(roomName).recursive
          val width = grid(0).size
          val height = grid.size

          def dirPos(dir: Pos): Pos = {
            dir match {
              case Pos(-1, 0) => Pos(0, height / 2)
              case Pos(1, 0) => Pos(width - 1, height / 2)
              case Pos(0, -1) => Pos(width / 2, 0)
              case Pos(0, 1) => Pos(width / 2, height - 1)
            }
          }

          val pos = dirPos(dir)

          val graphTraversal = new LongGraphTraversal[(Pos, Pos)] {
            override val startNode: (Pos, Pos) = (pos, dir)

            override def neighbors(poss: (Pos, Pos)): IterableOnce[((Pos, Pos), Long)] = {
              val pos = poss._1
              val dir = poss._2
              val distsInner = edgeDists(grid(pos), depth - 1, dir).map((newDir, dist) => (pos, newDir) -> dist)
              val distsOuter = {
                val newPos = pos + dir
                val newDir = -dir
                if (grid.containsPos(newPos))
                  Map((newPos, newDir) -> 1L)
                else
                  Map.empty
              }
              distsInner ++ distsOuter
            }
          }

          val distances = longDijkstraTraverse(graphTraversal)
          val r = Pos.axisOffsets.view
            .filter(_ != dir)
            .flatMap(p => distances.get((dirPos(p), p)).map(p -> _.toLong))
            .toMap
          //println(r)
          r
        }
      })

      edgeDists
    }

    override def fewestSteps(rooms: Rooms, depth: Int): Long = {
      val edgeDists = makeEdgeDists(rooms)
      edgeDists('T', depth + 1, Pos(-1, 0))(Pos(1, 0))
    }
  }


  def parseGrid(s: String): Grid[Char] = s.linesIterator.map(_.toVector).toVector

  def parseRoom(s: String): (RoomName, Room) = s match {
    case s"Room \"$roomName\":\n\n$recursiveStr\n\n$mundaneStr" =>
      roomName.head -> Room(
        recursive = parseGrid(recursiveStr),
        mundane = parseGrid(mundaneStr).mapGrid(_ == '#')
      )
  }

  def parseRooms(input: String): Rooms = input.split("\n\n\n").toSeq.map(parseRoom).toMap

  lazy val input: String = scala.io.Source.fromInputStream(getClass.getResourceAsStream("day12.txt")).mkString.trim

  def main(args: Array[String]): Unit = {
    println(GeneralMiddleStartSolution.fewestSteps(parseRooms(input)))
  }
}
