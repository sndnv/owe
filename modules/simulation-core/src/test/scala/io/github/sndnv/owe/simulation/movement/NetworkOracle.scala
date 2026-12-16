package io.github.sndnv.owe.simulation.movement

import io.github.sndnv.owe.api.map.MapSize
import io.github.sndnv.owe.api.map.TileCoordinate
import io.github.sndnv.owe.simulation.map.MapContent

import scala.collection.immutable.SortedMap
import scala.collection.immutable.SortedSet
import scala.collection.mutable

object NetworkOracle {
  final case class Result(networks: Vector[Int], junctions: Vector[(TileCoordinate, Vector[NetworkGraph.Link])])

  private val steps: Vector[(Int, Int)] = Vector((0, -1), (1, 0), (0, 1), (-1, 0))

  def of(size: MapSize, classOf: TileCoordinate => Int, passageAt: TileCoordinate => Boolean): Result = {
    val network = SortedSet.from(MapContent.rowMajor(size).filter(classOf(_) != 0))
    def at(tile: TileCoordinate, direction: Int): Option[TileCoordinate] = {
      val (dx, dy) = steps(direction)
      val x = tile.x + dx
      val y = tile.y + dy
      Option.when(x >= 0 && y >= 0 && x < size.width && y < size.height)(TileCoordinate(x = x, y = y)).filter(network.contains)
    }
    def around(tile: TileCoordinate): Vector[TileCoordinate] = steps.indices.toVector.flatMap(at(tile, _))
    def groups(members: SortedSet[TileCoordinate]): Vector[SortedSet[TileCoordinate]] = {
      val assigned = mutable.TreeSet.empty[TileCoordinate]
      members.toVector.flatMap { start =>
        Option.when(!assigned.contains(start)) {
          var frontier = Vector(start)
          assigned += start
          val found = mutable.TreeSet(start)
          while (frontier.nonEmpty) {
            frontier = frontier.flatMap(around).filter(next => members.contains(next) && !assigned.contains(next)).distinct
            assigned ++= frontier
            found ++= frontier
          }
          SortedSet.from(found)
        }
      }
    }

    val ids = SortedMap.from(groups(network).zipWithIndex.flatMap((group, index) => group.toVector.map(_ -> (index + 1))))
    val junctions = network.filter { tile =>
      val next = around(tile)
      next.size != 2 || next.exists(classOf(_) != classOf(tile)) || passageAt(tile)
    }
    val plain = network.diff(junctions)
    val cycles = groups(plain).filterNot(_.exists(tile => around(tile).exists(junctions.contains))).map(_.head)
    val nodes = junctions ++ cycles

    def link(origin: TileCoordinate, direction: Int): NetworkGraph.Link = {
      val path = mutable.ArrayBuffer(origin, at(origin, direction).getOrElse(origin))
      while (!nodes.contains(path.last)) path += around(path.last).filterNot(_ == path(path.size - 2)).head
      val last = path.last
      val previous = path(path.size - 2)
      NetworkGraph.Link(
        direction = direction,
        to = last,
        arrival = steps.indices.find(at(last, _).contains(previous)).getOrElse(-1),
        movementClass = if (path.size > 2) classOf(path(1)) else 0,
        length = path.size - 2
      )
    }

    Result(
      networks = MapContent.rowMajor(size).map(tile => ids.getOrElse(tile, 0)),
      junctions = nodes.toVector.map(node => node -> steps.indices.toVector.filter(at(node, _).isDefined).map(link(node, _)))
    )
  }
}
