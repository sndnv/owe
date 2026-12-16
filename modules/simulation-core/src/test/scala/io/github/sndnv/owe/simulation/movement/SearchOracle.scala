package io.github.sndnv.owe.simulation.movement

import io.github.sndnv.owe.api.entity.EntityId
import io.github.sndnv.owe.api.map.MapSize
import io.github.sndnv.owe.api.map.TileCoordinate

import scala.collection.mutable

final class SearchOracle(size: MapSize, registry: MovementRegistry, tiles: MovementTiles, hierarchy: Boolean = false) {
  private val tilesPerLayer: Int = size.width * size.height
  private val crossings = mutable.TreeMap.empty[(Int, Int, Int), Vector[(TileCoordinate, TileCoordinate)]]

  def distancesFrom(profile: Int, from: PathSearch.Step): Vector[Long] = {
    val distances = Array.fill(registry.layers.size * tilesPerLayer)(Long.MaxValue)
    val pending = mutable.PriorityQueue.empty[(Long, Int)](using Ordering[(Long, Int)].reverse)
    distances(indexOf(from)) = 0L
    pending.enqueue((0L, indexOf(from)))
    while (pending.nonEmpty) {
      val (cost, index) = pending.dequeue()
      if (distances(index) == cost) {
        movesFrom(profile, stepOf(index)).foreach { (next, price) =>
          if (cost + price < distances(indexOf(next))) {
            distances(indexOf(next)) = cost + price
            pending.enqueue((cost + price, indexOf(next)))
          }
        }
      }
    }
    distances.toVector
  }

  def evaluate(distances: Vector[Long], targets: Vector[PathSearch.Target], maxCost: Long): Option[(Long, Option[EntityId])] = {
    val reached = targets.flatMap { target =>
      Option(distances(indexOf(target.step))).filter(cost => cost != Long.MaxValue && cost <= maxCost).map(_ -> target.entity)
    }
    reached.map(_._1).minOption.map(cost => cost -> reached.filter(_._1 == cost).map(_._2).min)
  }

  def search(
    profile: Int,
    from: PathSearch.Step,
    targets: Vector[PathSearch.Target],
    maxCost: Long
  ): Option[(Long, Option[EntityId])] =
    evaluate(distances = distancesFrom(profile = profile, from = from), targets = targets, maxCost = maxCost)

  def distanceTo(distances: Vector[Long], step: PathSearch.Step): Long =
    distances(indexOf(step))

  def costOf(profile: Int, from: PathSearch.Step, to: PathSearch.Step): Option[Long] =
    movesFrom(profile, from).collect { case (next, price) if next == to => price }.minOption

  private def movesFrom(profile: Int, from: PathSearch.Step): Vector[(PathSearch.Step, Long)] = {
    val costs = registry.costs(profile)
    val definition = registry.profiles(profile)
    val transitions = tiles.passagesAt(from.tile).flatMap { transition =>
      val (first, second) = registry.transitionLayers(transition)
      val other = if (first == from.layer) Some(second) else if (second == from.layer) Some(first) else None
      other
        .filter(_ => definition.transitions.contains(registry.transitions(transition).name))
        .filter(layer => costs(layer).weights(tiles.classAt(layer, from.tile)) > 0)
        .map(layer => PathSearch.Step(layer = layer, tile = from.tile) -> registry.transitions(transition).cost.toLong)
    }
    val walks =
      if (!registry.networkLayers.contains(from.layer) || tiles.classAt(from.layer, from.tile) == 0) Vector.empty
      else {
        val layerCosts = costs(from.layer)
        Vector((0, -1), (1, 0), (0, 1), (-1, 0)).flatMap { (columns, rows) =>
          val x = from.tile.x + columns
          val y = from.tile.y + rows
          Option.when(x >= 0 && x < size.width && y >= 0 && y < size.height)(TileCoordinate(x = x, y = y)).flatMap { to =>
            val weight = layerCosts.weights(tiles.classAt(from.layer, to))
            val rise = (BigInt(tiles.heightAt(from.tile)) - tiles.heightAt(to)).abs
            val ramp = layerCosts.ramps(tiles.classAt(from.layer, from.tile)) || layerCosts.ramps(tiles.classAt(from.layer, to))
            Option.when(weight > 0 && (rise <= layerCosts.maxStep || ramp)) {
              PathSearch.Step(layer = from.layer, tile = to) -> 256L * weight
            }
          }
        }
      }
    val steps =
      if (!registry.gridLayers.contains(from.layer)) Vector.empty
      else {
        gridOf(from.layer, profile)
          .stepsFrom(from.tile)
          .filter(step => allows(profile = profile, from = from, to = step.to))
          .map { step =>
            PathSearch.Step(layer = from.layer, tile = step.to) -> step.cost.toLong
          }
      }
    transitions ++ walks ++ steps
  }

  private def allows(profile: Int, from: PathSearch.Step, to: TileCoordinate): Boolean = {
    val chunk = size.chunkIndex(from.tile)
    !hierarchy || chunk == size.chunkIndex(to) || crossings
      .getOrElseUpdate((from.layer, profile, chunk), gridOf(from.layer, profile).transitionsIn(chunk))
      .contains((from.tile, to))
  }

  private def gridOf(layer: Int, profile: Int): GridOracle =
    GridOracle(
      size = size,
      classOf = tiles.classAt(layer, _),
      heightOf = tiles.heightAt,
      passageAt = tiles.hasPassage(layer, _),
      costs = registry.costs(profile)(layer)
    )

  private def indexOf(step: PathSearch.Step): Int =
    step.layer * tilesPerLayer + step.tile.y * size.width + step.tile.x

  private def stepOf(index: Int): PathSearch.Step =
    PathSearch.Step(
      layer = index / tilesPerLayer,
      tile = TileCoordinate(x = (index % tilesPerLayer) % size.width, y = (index % tilesPerLayer) / size.width)
    )
}
