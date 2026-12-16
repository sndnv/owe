package io.github.sndnv.owe.simulation.movement

import io.github.sndnv.owe.api.entity.EntityId
import io.github.sndnv.owe.api.map.MapSize
import io.github.sndnv.owe.api.map.TileCoordinate
import io.github.sndnv.owe.api.movement.Movement
import io.github.sndnv.owe.simulation.map.MapStore
import it.unimi.dsi.fastutil.ints.IntArrayList

import scala.collection.Searching
import scala.collection.immutable.SortedMap
import scala.collection.immutable.SortedSet

final class PathSearch(size: MapSize, registry: MovementRegistry, tiles: MovementTiles, graphOf: Int => NetworkGraph) {
  private val tileCount: Long = size.chunkCount.toLong * MapStore.ChunkTiles

  private val grids: SortedMap[Int, GridGraph] =
    SortedMap.from(
      registry.gridLayers.map(layer => layer -> GridGraph(size = size, layer = layer, tiles = tiles, registry = registry))
    )

  private val estimates: Vector[PathSearch.Estimate] =
    registry.costs.map { costs =>
      val used = costs.indices.toVector.filter(costs(_).lowest > 0)
      PathSearch.Estimate(
        weight = used.map(costs(_).lowest).min,
        manhattan = used.forall(registry.networkLayers.contains)
      )
    }

  def gridOf(layer: Int): GridGraph =
    grids(layer)

  def search(profile: Int, from: PathSearch.Step, targets: Vector[PathSearch.Target], maxCost: Long): PathSearch.Result = {
    val graphs = SortedMap.from(registry.networkLayers.map(layer => layer -> graphOf(layer)))
    if (targets.isEmpty) {
      PathSearch.Result.NotFound(expanded = 0)
    } else {
      val costs = registry.costs(profile)
      val estimate = estimates(profile)
      val goals = targets.foldLeft(SortedMap.empty[Long, Option[EntityId]]) { (found, target) =>
        val state = stateOf(target.step.layer, target.step.tile)
        found.updated(state, found.get(state).fold(target.entity)(Ordering[Option[EntityId]].min(_, target.entity)))
      }
      val goalsIn = targets.foldLeft(SortedMap.empty[(Int, Int), Vector[TileCoordinate]]) { (found, target) =>
        val key = (target.step.layer, size.chunkIndex(target.step.tile))
        found.updated(key, found.getOrElse(key, Vector.empty) :+ target.step.tile)
      }
      val left = targets.map(_.step.tile.x).min
      val right = targets.map(_.step.tile.x).max
      val top = targets.map(_.step.tile.y).min
      val bottom = targets.map(_.step.tile.y).max

      val frontier = Frontier()
      val directions = IntArrayList()
      val layers = IntArrayList()
      val positions = IntArrayList()

      def estimateFrom(tile: TileCoordinate): Long = {
        val columns = Math.max(0, Math.max(left - tile.x, tile.x - right)).toLong
        val rows = Math.max(0, Math.max(top - tile.y, tile.y - bottom)).toLong
        val distance =
          if (estimate.manhattan) (columns + rows) * Movement.Straight
          else Math.min(columns, rows) * Movement.Diagonal + Math.abs(columns - rows) * Movement.Straight
        distance * estimate.weight
      }

      def push(step: PathSearch.Step, cost: Long, parent: Int, direction: Int): Unit =
        if (
          frontier.push(state = stateOf(step.layer, step.tile), cost = cost, estimate = estimateFrom(step.tile), parent = parent)
        ) {
          directions.add(direction)
          layers.add(step.layer)
          positions.add(step.tile.value): Unit
        }

      def stepOf(entry: Int): PathSearch.Step =
        PathSearch.Step(layer = layers.getInt(entry), tile = TileCoordinate.fromValue(positions.getInt(entry)))

      def expand(entry: Int): Unit = {
        val layer = layers.getInt(entry)
        val tile = TileCoordinate.fromValue(positions.getInt(entry))
        val cost = frontier.costOf(entry)
        tiles.crossingsFrom(profile = profile, layer = layer, tile = tile).foreach { (other, transition) =>
          push(
            step = PathSearch.Step(layer = other, tile = tile),
            cost = cost + registry.transitions(transition).cost,
            parent = entry,
            direction = PathSearch.Crossing
          )
        }
        graphs.get(layer).filter(_ => tiles.classAt(layer, tile) != 0).foreach { graph =>
          graph.directionsFrom(tile).foreach { direction =>
            val stretch = graph.stretch(tile, direction)
            val walked = (tile +: stretch)
              .zip(stretch)
              .takeWhile((previous, current) => tiles.canStep(layer = layer, costs = costs(layer), from = previous, to = current))
              .map(_._2)
            walked
              .zip(
                walked
                  .scanLeft(cost) { (total, current) =>
                    total + Movement.Straight * tiles.weightAt(layer = layer, costs = costs(layer), tile = current)
                  }
                  .tail
              )
              .zipWithIndex
              .foreach { case ((current, total), index) =>
                if (index == stretch.size - 1 || goals.contains(stateOf(layer, current))) {
                  push(step = PathSearch.Step(layer = layer, tile = current), cost = total, parent = entry, direction = direction)
                }
              }
          }
        }
        grids.get(layer).foreach { grid =>
          if (tiles.weightAt(layer = layer, costs = costs(layer), tile = tile) == 0) {
            grid.stepsFrom(profile = profile, tile = tile).foreach { step =>
              push(
                step = PathSearch.Step(layer = layer, tile = step.to),
                cost = cost + step.cost,
                parent = entry,
                direction = PathSearch.Within
              )
            }
          } else {
            val chunkIndex = size.chunkIndex(tile)
            val chunk = grid.chunk(profile = profile, chunk = chunkIndex)
            lazy val within = grid.costsWithin(profile = profile, origin = tile)
            def reach(target: TileCoordinate): Unit = {
              val distance = within(target.indexInChunk)
              if (distance != GridGraph.Unreached) {
                push(
                  step = PathSearch.Step(layer = layer, tile = target),
                  cost = cost + distance,
                  parent = entry,
                  direction = PathSearch.Within
                )
              }
            }
            chunk.nodes.search(tile) match {
              case Searching.Found(node) =>
                chunk.edges.filter(_.from == node).foreach { edge =>
                  push(
                    step = PathSearch.Step(layer = layer, tile = chunk.nodes(edge.to)),
                    cost = cost + edge.cost,
                    parent = entry,
                    direction = PathSearch.Within
                  )
                }
                chunk.crossings.filter(_.from == node).foreach { crossing =>
                  push(
                    step = PathSearch.Step(layer = layer, tile = crossing.to),
                    cost = cost + crossing.cost,
                    parent = entry,
                    direction = PathSearch.Crossing
                  )
                }
              case _ =>
                chunk.nodes.foreach(reach)
            }
            goalsIn.get((layer, chunkIndex)).foreach(_.foreach(reach))
          }
        }
      }

      def joined(parent: Int, child: Int): (Vector[PathSearch.Step], Long) = {
        val step = stepOf(child)
        val cost = frontier.costOf(child) - frontier.costOf(parent)
        if (directions.getInt(child) == PathSearch.Crossing) {
          (Vector(step), cost)
        } else {
          val stretch = graphs(step.layer).stretch(stepOf(parent).tile, directions.getInt(child))
          ((stretch.takeWhile(_ != step.tile) :+ step.tile).map(tile => PathSearch.Step(layer = step.layer, tile = tile)), cost)
        }
      }

      def routeTo(entry: Int): (Vector[PathSearch.Step], Long, Int) = {
        val chain = frontier.chainTo(entry)
        val legs = chain.tail.foldLeft(Vector(Vector(chain.head))) { (found, child) =>
          if (grids.contains(layers.getInt(child)) && layers.getInt(found.last.last) == layers.getInt(child)) {
            found.init :+ (found.last :+ child)
          } else {
            found :+ Vector(child)
          }
        }
        legs.zipWithIndex.foldLeft((Vector.empty[PathSearch.Step], 0L, 0)) { case ((steps, total, refinements), (leg, index)) =>
          val (arrival, arrivalCost) = if (index == 0) (Vector(stepOf(leg.head)), 0L) else joined(legs(index - 1).last, leg.head)
          val route = grids
            .get(layers.getInt(leg.head))
            .fold(GridGraph.Route(tiles = Vector.empty, cost = 0L, expanded = 0)) { grid =>
              grid.routeThrough(
                profile = profile,
                from = stepOf(leg.head).tile,
                to = stepOf(leg.last).tile,
                chunks = SortedSet.from(leg.map(part => size.chunkIndex(stepOf(part).tile)))
              )
            }
          val refined = route.tiles.map(tile => PathSearch.Step(layer = layers.getInt(leg.head), tile = tile))
          (steps ++ arrival ++ refined, total + arrivalCost + route.cost, refinements + route.expanded)
        }
      }

      push(step = from, cost = 0L, parent = Frontier.Empty, direction = PathSearch.Crossing)
      var expanded = 0
      var found = Frontier.Empty
      def limit: Long = if (found == Frontier.Empty) maxCost else frontier.costOf(found)
      var entry = frontier.next(limit)
      while (entry != Frontier.Empty) {
        expanded += 1
        goals.get(frontier.stateOf(entry)).foreach { entity =>
          if (found == Frontier.Empty || Ordering[Option[EntityId]].lt(entity, goals(frontier.stateOf(found)))) {
            found = entry
          }
        }
        expand(entry)
        entry = frontier.next(limit)
      }

      if (found == Frontier.Empty) {
        PathSearch.Result.NotFound(expanded = expanded)
      } else {
        val (steps, cost, refinements) = routeTo(found)
        PathSearch.Result.Found(
          target = goals(frontier.stateOf(found)),
          steps = steps,
          cost = cost,
          expanded = expanded + refinements
        )
      }
    }
  }

  private def stateOf(layer: Int, tile: TileCoordinate): Long =
    layer * tileCount + MapStore.indexOf(size, tile)
}

object PathSearch {
  val Crossing: Int = -1
  val Within: Int = -2

  final case class Step(layer: Int, tile: TileCoordinate)

  final case class Target(step: Step, entity: Option[EntityId])

  final case class Estimate(weight: Int, manhattan: Boolean)

  sealed trait Result {
    def expanded: Int
  }

  object Result {
    final case class Found(target: Option[EntityId], steps: Vector[Step], cost: Long, expanded: Int) extends Result

    final case class NotFound(expanded: Int) extends Result
  }
}
