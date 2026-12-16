package io.github.sndnv.owe.simulation.movement

import io.github.sndnv.owe.api.map.TileCoordinate
import io.github.sndnv.owe.api.map.TileLayer
import io.github.sndnv.owe.simulation.SimulationState
import io.github.sndnv.owe.simulation.map.MapContent
import io.github.sndnv.owe.simulation.map.MapStore

import scala.collection.mutable

final class MovementTiles(mapStore: MapStore, registry: MovementRegistry) {
  private val size = mapStore.size
  private val classes: Vector[Array[Byte]] = registry.layers.map(_ => new Array[Byte](size.chunkCount * MapStore.ChunkTiles))
  private val passages: mutable.TreeMap[Int, Vector[Int]] = mutable.TreeMap.empty
  private val versions: Vector[Array[Long]] = registry.layers.map(_ => new Array[Long](size.chunkCount))

  registry.terrains.foreach { (layer, terrain) =>
    MapContent.rowMajor(size).foreach { tile =>
      val value = mapStore.get(terrain, tile)
      requireClass(layer = layer, tile = tile, value = value)
      classes(layer)(MapStore.indexOf(size, tile)) = value.toByte
    }
  }

  def isTerrain(layer: TileLayer): Boolean =
    registry.terrains.exists(_._2 eq layer)

  def checkTerrain(layer: TileLayer.OfInt, tile: TileCoordinate, value: Int): Unit =
    registry.terrains
      .filter(_._2 eq layer)
      .foreach((movementLayer, _) => requireClass(layer = movementLayer, tile = tile, value = value))

  def refresh(tile: TileCoordinate, surfaceOf: Option[Int], transitions: Vector[Int]): Vector[Int] = {
    val position = MapStore.indexOf(size, tile)
    val chunk = size.chunkIndex(tile)
    val reclassified = registry.layers.indices.toVector.filter { layer =>
      val value = surfaceOf.fold(terrainOf(layer, tile))(registry.surfaces(_)(layer))
      val changed = classes(layer)(position) != value
      if (changed) {
        classes(layer)(position) = value.toByte
        versions(layer)(chunk) += 1L
      }
      changed
    }
    val current = passages.getOrElse(tile.value, Vector.empty)
    val connected = (current.diff(transitions) ++ transitions.diff(current)).flatMap { transition =>
      val (from, to) = registry.transitionLayers(transition)
      versions(from)(chunk) += 1L
      versions(to)(chunk) += 1L
      Vector(from, to)
    }
    if (transitions.isEmpty) passages -= tile.value else passages(tile.value) = transitions
    (reclassified ++ connected).distinct.sorted
  }

  def classAt(layer: Int, tile: TileCoordinate): Int =
    classes(layer)(MapStore.indexOf(size, tile)).toInt

  def hasPassage(layer: Int, tile: TileCoordinate): Boolean =
    passages
      .get(tile.value)
      .exists(_.exists { transition =>
        val (from, to) = registry.transitionLayers(transition)
        from == layer || to == layer
      })

  def passagesAt(tile: TileCoordinate): Vector[Int] =
    passages.getOrElse(tile.value, Vector.empty)

  def weightAt(layer: Int, costs: MovementRegistry.Costs, tile: TileCoordinate): Int =
    costs.weights(classAt(layer, tile))

  def canStep(layer: Int, costs: MovementRegistry.Costs, from: TileCoordinate, to: TileCoordinate): Boolean =
    weightAt(layer = layer, costs = costs, tile = to) > 0 && (
      Math.abs(heightAt(from).toLong - heightAt(to)) <= costs.maxStep ||
        costs.ramps(classAt(layer, from)) || costs.ramps(classAt(layer, to))
    )

  def isStep(layer: Int, costs: MovementRegistry.Costs, from: TileCoordinate, to: TileCoordinate): Boolean =
    canStep(layer = layer, costs = costs, from = from, to = to) && (from.x == to.x || from.y == to.y ||
      Vector(TileCoordinate(x = to.x, y = from.y), TileCoordinate(x = from.x, y = to.y)).forall { corner =>
        canStep(layer = layer, costs = costs, from = from, to = corner) && canStep(
          layer = layer,
          costs = costs,
          from = corner,
          to = to
        )
      })

  def crossingsFrom(profile: Int, layer: Int, tile: TileCoordinate): Vector[(Int, Int)] =
    passagesAt(tile).filter(registry.listed(profile)(_)).flatMap { transition =>
      val (first, second) = registry.transitionLayers(transition)
      Vector(first -> second, second -> first)
        .collect { case (here, there) if here == layer => there }
        .filter(other => weightAt(layer = other, costs = registry.costs(profile)(other), tile = tile) > 0)
        .map(_ -> transition)
    }

  def heightAt(tile: TileCoordinate): Int =
    mapStore.height(tile)

  def versionOf(layer: Int, chunk: Int): Long =
    versions(layer)(chunk)

  def heightChanged(tile: TileCoordinate): Unit = {
    val chunk = size.chunkIndex(tile)
    versions.foreach(_(chunk) += 1L)
  }

  def state: Vector[SimulationState.LayerVersions] =
    registry.layers
      .zip(versions)
      .map((layer, values) => SimulationState.LayerVersions(layer = layer.name, versions = values.toVector))

  def restore(layers: Vector[SimulationState.LayerVersions]): Unit = {
    require(
      layers.map(_.layer) == registry.layers.map(_.name),
      s"Movement layers [${layers.map(_.layer).mkString(", ")}] do not match the movement layers [${registry.layers.map(_.name).mkString(", ")}]"
    )
    layers.zip(versions).foreach { (stored, values) =>
      require(
        stored.versions.size == size.chunkCount,
        s"Movement layer [${stored.layer}] has [${stored.versions.size}] chunk versions for [${size.chunkCount}] chunks"
      )
      require(
        stored.versions.forall(_ >= 0L),
        s"Chunk versions of movement layer [${stored.layer}] must not be negative but [${stored.versions.mkString(", ")}] provided"
      )
      stored.versions.copyToArray(values): Unit
    }
  }

  def classesOf(layer: Int): Vector[Int] =
    MapContent.rowMajor(size).map(tile => classes(layer)(MapStore.indexOf(size, tile)).toInt)

  def passageTiles: Vector[(TileCoordinate, Vector[String])] =
    passages.toVector.map((tile, transitions) => TileCoordinate.fromValue(tile) -> transitions.map(registry.transitions(_).name))

  private def terrainOf(layer: Int, tile: TileCoordinate): Int =
    registry.layers(layer).terrain.fold(0)(mapStore.get(_, tile))

  private def requireClass(layer: Int, tile: TileCoordinate, value: Int): Unit = {
    val movementLayer = registry.layers(layer)
    require(
      value >= 0 && value <= movementLayer.classes.size,
      s"Terrain value [$value] at [${tile.x}, ${tile.y}] is not a class of movement layer [${movementLayer.name}]"
    )
  }
}
