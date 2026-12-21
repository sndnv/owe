package io.github.sndnv.owe.simulation.movement

import io.github.sndnv.owe.api.map.MapSize
import io.github.sndnv.owe.api.map.TileCoordinate
import io.github.sndnv.owe.api.movement.Hub
import io.github.sndnv.owe.api.movement.Movement
import io.github.sndnv.owe.simulation.map.MapStore
import it.unimi.dsi.fastutil.ints.IntArrayList

import java.util.BitSet

final class HubTree(
  size: MapSize,
  graph: NetworkGraph,
  tiles: MovementTiles,
  layer: Int,
  costs: MovementRegistry.Costs,
  direction: Hub.Direction,
  val roots: Vector[TileCoordinate]
) {
  private val frontier = Frontier()
  private val directions = IntArrayList()
  private val positions = IntArrayList()
  private val done = BitSet()
  private var expanded: Int = 0

  val keys: Vector[Int] = roots.map(graph.keyAt).distinct.sorted

  roots.foreach(root => push(tile = root, cost = 0L, parent = Frontier.Empty, towards = HubTree.Root))

  def reach(tile: TileCoordinate, limit: Long = Long.MaxValue): Option[HubTree.Reach] = {
    val ways = waysFrom(tile)
    if (ways.nonEmpty) settle(tile = tile, ways = ways, limit = limit)
    lookup(tile = tile, ways = ways).filter(_.cost <= limit)
  }

  private[movement] def settled: Int =
    expanded

  private def settle(tile: TileCoordinate, ways: Vector[HubTree.Way], limit: Long): Unit = {
    var bound = (settledCost(tile) ++ ways.flatMap(way => settledCost(way.end).map(_ + way.cost))).foldLeft(limit)(Math.min)
    var entry = frontier.next(bound)
    while (entry != Frontier.Empty) {
      expand(entry)
      val point = tileOf(entry)
      val cost = frontier.costOf(entry)
      if (point == tile) bound = Math.min(bound, cost)
      ways.foreach(way => if (way.end == point) bound = Math.min(bound, cost + way.cost))
      entry = frontier.next(bound)
    }
  }

  private def settledCost(tile: TileCoordinate): Option[Long] = {
    val entry = entryOf(tile)
    Option.when(entry != Frontier.Empty && done.get(entry))(frontier.costOf(entry))
  }

  private def waysFrom(tile: TileCoordinate): Vector[HubTree.Way] =
    if (tiles.classAt(layer, tile) == 0) {
      Vector.empty
    } else {
      graph.directionsFrom(tile).flatMap { towards =>
        val stretch = graph.stretch(tile, towards)
        val stop = stretch.indexWhere(roots.contains)
        val ahead = if (stop < 0) stretch else stretch.take(stop + 1)
        val walk = direction match {
          case Hub.Direction.To   => tile +: ahead
          case Hub.Direction.From => ahead.reverse :+ tile
        }
        costOf(walk).map(cost => HubTree.Way(end = ahead.last, walk = walk, cost = cost))
      }
    }

  private def lookup(tile: TileCoordinate, ways: Vector[HubTree.Way]): Option[HubTree.Reach] = {
    val entry = entryOf(tile)
    if (entry != Frontier.Empty) {
      Some(HubTree.Reach(cost = frontier.costOf(entry), entry = entry, walk = Vector(tile)))
    } else {
      ways
        .flatMap { way =>
          val end = entryOf(way.end)
          Option.when(end != Frontier.Empty)(
            HubTree.Reach(cost = frontier.costOf(end) + way.cost, entry = end, walk = way.walk)
          )
        }
        .minByOption(_.cost)
    }
  }

  def routeOf(reach: HubTree.Reach): Vector[TileCoordinate] = {
    val chain = frontier.chainTo(reach.entry)
    direction match {
      case Hub.Direction.To =>
        val towardsRoot = chain.reverse
        reach.walk ++ towardsRoot.lazyZip(towardsRoot.tail).flatMap { (child, parent) =>
          graph.stretch(tileOf(parent), directions.getInt(child)).reverse.tail :+ tileOf(parent)
        }
      case Hub.Direction.From =>
        (tileOf(chain.head) +: chain.lazyZip(chain.tail).flatMap { (parent, child) =>
          graph.stretch(tileOf(parent), directions.getInt(child))
        }) ++ reach.walk.tail
    }
  }

  private def expand(entry: Int): Unit = {
    expanded += 1
    done.set(entry)
    val point = tileOf(entry)
    graph.directionsFrom(point).foreach { towards =>
      val stretch = graph.stretch(point, towards)
      val walk = direction match {
        case Hub.Direction.To   => stretch.reverse :+ point
        case Hub.Direction.From => point +: stretch
      }
      costOf(walk).foreach { cost =>
        push(tile = stretch.last, cost = frontier.costOf(entry) + cost, parent = entry, towards = towards)
      }
    }
  }

  private def costOf(walk: Vector[TileCoordinate]): Option[Long] = {
    var total = 0L
    var index = 1
    while (index < walk.size && tiles.canStep(layer = layer, costs = costs, from = walk(index - 1), to = walk(index))) {
      total += Movement.Straight.toLong * tiles.weightAt(layer = layer, costs = costs, tile = walk(index))
      index += 1
    }
    Option.when(index == walk.size)(total)
  }

  private def push(tile: TileCoordinate, cost: Long, parent: Int, towards: Int): Unit =
    if (frontier.push(state = MapStore.indexOf(size, tile).toLong, cost = cost, estimate = 0L, parent = parent)) {
      directions.add(towards)
      positions.add(tile.value): Unit
    }

  private def entryOf(tile: TileCoordinate): Int =
    frontier.entryOf(MapStore.indexOf(size, tile).toLong)

  private def tileOf(entry: Int): TileCoordinate =
    TileCoordinate.fromValue(positions.getInt(entry))
}

object HubTree {
  val Root: Int = -1

  final case class Reach(cost: Long, entry: Int, walk: Vector[TileCoordinate])

  final case class Way(end: TileCoordinate, walk: Vector[TileCoordinate], cost: Long)
}
