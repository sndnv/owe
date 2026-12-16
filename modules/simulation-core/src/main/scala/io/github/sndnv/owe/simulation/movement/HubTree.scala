package io.github.sndnv.owe.simulation.movement

import io.github.sndnv.owe.api.map.MapSize
import io.github.sndnv.owe.api.map.TileCoordinate
import io.github.sndnv.owe.api.movement.Hub
import io.github.sndnv.owe.api.movement.Movement
import io.github.sndnv.owe.simulation.map.MapStore
import it.unimi.dsi.fastutil.ints.IntArrayList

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

  val keys: Vector[Int] = roots.map(graph.keyAt).distinct.sorted

  roots.foreach(root => push(tile = root, cost = 0L, parent = Frontier.Empty, towards = HubTree.Root))
  Iterator.continually(frontier.next(Long.MaxValue)).takeWhile(_ != Frontier.Empty).foreach(expand)

  def reach(tile: TileCoordinate): Option[HubTree.Reach] = {
    val entry = entryOf(tile)
    if (entry != Frontier.Empty) {
      Some(HubTree.Reach(cost = frontier.costOf(entry), entry = entry, walk = Vector(tile)))
    } else if (tiles.classAt(layer, tile) == 0) {
      None
    } else {
      graph
        .directionsFrom(tile)
        .flatMap { towards =>
          val stretch = graph.stretch(tile, towards)
          val ahead = stretch.take(stretch.indexWhere(entryOf(_) != Frontier.Empty) + 1)
          ahead.lastOption.flatMap { point =>
            val walk = direction match {
              case Hub.Direction.To   => tile +: ahead
              case Hub.Direction.From => ahead.reverse :+ tile
            }
            costOf(walk).map { cost =>
              HubTree.Reach(cost = frontier.costOf(entryOf(point)) + cost, entry = entryOf(point), walk = walk)
            }
          }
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

  private def costOf(walk: Vector[TileCoordinate]): Option[Long] =
    Option.when(walk.lazyZip(walk.tail).forall((from, to) => tiles.canStep(layer = layer, costs = costs, from = from, to = to))) {
      walk.tail.map(tile => Movement.Straight.toLong * tiles.weightAt(layer = layer, costs = costs, tile = tile)).sum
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
}
