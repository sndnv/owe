package io.github.sndnv.owe.simulation.map

import io.github.sndnv.owe.api.input.Routing
import io.github.sndnv.owe.api.map.MapSize
import io.github.sndnv.owe.api.map.TileCoordinate
import io.github.sndnv.owe.simulation.movement.NetworkGraph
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
          .when(size.bounds.contains(from) && size.bounds.contains(to) && passable(to))(
            distances(from = from, to = to, size = size, passable = passable)
          )
          .filter(_.get(from) >= 0)
          .map(found => Vector.iterate(from, found.get(from) + 1)(tile => closer(found = found, size = size, tile = tile)))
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
  ): Routes.Distances = {
    val found = Routes.Distances(size)
    found.put(to, 0)
    val pending = IntArrayFIFOQueue()
    pending.enqueue(to.value)
    while (!pending.isEmpty && found.get(from) == Unknown) {
      val current = TileCoordinate.fromValue(pending.dequeueInt())
      val distance = found.get(current) + 1
      Order.foreach { direction =>
        if (NetworkGraph.isInside(size = size, tile = current, direction = direction)) {
          val next = NetworkGraph.stepTo(tile = current, direction = direction)
          if (found.get(next) == Unknown) {
            if (passable(next)) {
              found.put(next, distance)
              pending.enqueue(next.value)
            } else found.put(next, Blocked)
          }
        }
      }
    }
    found
  }

  private def closer(found: Routes.Distances, size: MapSize, tile: TileCoordinate): TileCoordinate = {
    val distance = found.get(tile) - 1
    val toward = Order.filter { direction =>
      NetworkGraph.isInside(size = size, tile = tile, direction = direction) &&
      found.get(NetworkGraph.stepTo(tile = tile, direction = direction)) == distance
    }.head
    NetworkGraph.stepTo(tile = tile, direction = toward)
  }

  private def span(from: Int, to: Int): Vector[Int] =
    (0 to Math.abs(to - from)).toVector.map(step => from + step * Integer.signum(to - from))

  private final class Distances(size: MapSize) {
    private val pages: Array[Array[Int]] = Array.fill(size.chunkCount)(Array.emptyIntArray)

    def get(tile: TileCoordinate): Int = {
      val page = pages(size.chunkIndex(tile))
      if (page.length == 0) Unknown else page(tile.indexInChunk) - 1
    }

    def put(tile: TileCoordinate, distance: Int): Unit = {
      val chunk = size.chunkIndex(tile)
      if (pages(chunk).length == 0) pages(chunk) = new Array[Int](MapStore.ChunkTiles)
      pages(chunk)(tile.indexInChunk) = distance + 1
    }
  }
}
