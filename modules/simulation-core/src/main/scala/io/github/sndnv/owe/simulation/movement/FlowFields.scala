package io.github.sndnv.owe.simulation.movement

import io.github.sndnv.owe.api.map.MapSize
import io.github.sndnv.owe.api.map.TileCoordinate

import scala.collection.immutable.SortedSet
import scala.collection.mutable

final class FlowFields(size: MapSize, registry: MovementRegistry, tiles: MovementTiles, gridOf: Int => GridGraph) {
  private val fields: mutable.TreeMap[FlowFields.Key, FlowField] = mutable.TreeMap.empty

  def fieldOf(key: FlowFields.Key): FlowField =
    fields.getOrElseUpdate(
      key,
      FlowField(
        size = size,
        grid = gridOf(key.layer),
        tiles = tiles,
        layer = key.layer,
        profile = key.profile,
        costs = registry.costs(key.profile)(key.layer),
        goal = key.goal
      )
    )

  def invalidate(layers: Vector[Int], chunk: Int): Unit =
    fields.filterInPlace((key, field) => !layers.contains(key.layer) || !field.dependsOn(chunk)): Unit

  def retain(used: Vector[FlowFields.Key]): Unit = {
    val kept = SortedSet.from(used)
    fields.filterInPlace((key, _) => kept.contains(key)): Unit
  }

  def clear(): Unit =
    fields.clear()

  def cached: Vector[FlowFields.Key] =
    fields.keys.toVector
}

object FlowFields {
  final case class Key(layer: Int, profile: Int, goal: TileCoordinate)

  object Key {
    given Ordering[Key] = (first: Key, second: Key) => {
      val byLayer = Integer.compare(first.layer, second.layer)
      val byProfile = Integer.compare(first.profile, second.profile)
      if (byLayer != 0) byLayer
      else if (byProfile != 0) byProfile
      else Integer.compare(first.goal.value, second.goal.value)
    }
  }
}
