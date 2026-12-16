package io.github.sndnv.owe.simulation.map

import io.github.sndnv.owe.api.input.Routing
import io.github.sndnv.owe.api.map.MapSize
import io.github.sndnv.owe.api.map.TileCoordinate
import io.github.sndnv.owe.simulation.movement.NetworkGraph
import it.unimi.dsi.fastutil.ints.Int2IntRBTreeMap
import it.unimi.dsi.fastutil.ints.IntArrayFIFOQueue

object Routes {
  def line(from: TileCoordinate, to: TileCoordinate, routing: Routing, size: MapSize)(
    passable: TileCoordinate => Boolean
  ): Option[Vector[TileCoordinate]] = {
    val horizontal = span(from.x, to.x).map(x => TileCoordinate(x = x, y = from.y))
    routing match {
      case Routing.Straight =>
        val straight =
          if (Math.abs(to.x - from.x) >= Math.abs(to.y - from.y)) horizontal
          else span(from.y, to.y).map(y => TileCoordinate(x = from.x, y = y))
        Some(straight.filter(size.bounds.contains))
      case Routing.LShape =>
        Some((horizontal ++ span(from.y, to.y).drop(1).map(y => TileCoordinate(x = to.x, y = y))).filter(size.bounds.contains))
      case Routing.Pathfind =>
        Option
          .when(size.bounds.contains(to) && passable(to))(distances(from = from, to = to, size = size, passable = passable))
          .filter(_.get(from.value) >= 0)
          .map(found => Vector.iterate(from, found.get(from.value) + 1)(tile => closer(found = found, size = size, tile = tile)))
    }
  }

  private val Unknown: Int = -1
  private val Blocked: Int = -2

  private val Order: Vector[Int] = Vector(1, 3, 0, 2)

  private def distances(
    from: TileCoordinate,
    to: TileCoordinate,
    size: MapSize,
    passable: TileCoordinate => Boolean
  ): Int2IntRBTreeMap = {
    val found = Int2IntRBTreeMap()
    found.defaultReturnValue(Unknown)
    found.put(to.value, 0): Unit
    val pending = IntArrayFIFOQueue()
    pending.enqueue(to.value)
    while (!pending.isEmpty && found.get(from.value) == Unknown) {
      val current = TileCoordinate.fromValue(pending.dequeueInt())
      neighbours(current, size).filter(next => found.get(next.value) == Unknown).foreach { next =>
        if (passable(next)) {
          found.put(next.value, found.get(current.value) + 1): Unit
          pending.enqueue(next.value)
        } else found.put(next.value, Blocked): Unit
      }
    }
    found
  }

  private def closer(found: Int2IntRBTreeMap, size: MapSize, tile: TileCoordinate): TileCoordinate =
    neighbours(tile, size).filter(next => found.get(next.value) == found.get(tile.value) - 1).head

  private def neighbours(tile: TileCoordinate, size: MapSize): Vector[TileCoordinate] =
    Order.flatMap(direction => NetworkGraph.neighbourOf(size = size, tile = tile, direction = direction))

  private def span(from: Int, to: Int): Vector[Int] =
    (0 to Math.abs(to - from)).toVector.map(step => from + step * Integer.signum(to - from))
}
