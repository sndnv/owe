package io.github.sndnv.owe.simulation.map

import io.github.sndnv.owe.api.core.Fixed
import io.github.sndnv.owe.api.core.Tick
import io.github.sndnv.owe.api.entity.EntityId
import io.github.sndnv.owe.api.map.MapSize
import io.github.sndnv.owe.api.map.TileCoordinate
import io.github.sndnv.owe.api.map.TileLayer
import io.github.sndnv.owe.api.map.TileRectangle
import io.github.sndnv.owe.api.module.migration.ColumnState
import io.github.sndnv.owe.simulation.SimulationState

final class MapStore private (val size: MapSize, val registry: LayerRegistry) {
  private val tiles: Int = size.chunkCount * MapStore.ChunkTiles
  private val heights: Array[Int] = new Array[Int](tiles)
  private val ints: Array[Array[Int]] = Array.fill(registry.ints.size)(new Array[Int](tiles))
  private val longs: Array[Array[Long]] = registry.longs.map(layer => Array.fill(tiles)(layer.default)).toArray
  private val booleans: Array[Array[Boolean]] = Array.fill(registry.booleans.size)(new Array[Boolean](tiles))
  private val versions: Array[Long] = new Array[Long](size.chunkCount)

  def height(tile: TileCoordinate): Int = heights(index(tile))
  def setHeight(tile: TileCoordinate, value: Int): Unit = write(values = heights, position = index(tile), value = value)

  def get(layer: TileLayer.OfInt, tile: TileCoordinate): Int = intValues(layer)(index(tile))
  def set(layer: TileLayer.OfInt, tile: TileCoordinate, value: Int): Unit =
    write(values = intValues(layer), position = index(tile), value = value)

  def get(layer: TileLayer.OfFixed, tile: TileCoordinate): Fixed = Fixed.fromRaw(intValues(layer)(index(tile)))
  def set(layer: TileLayer.OfFixed, tile: TileCoordinate, value: Fixed): Unit =
    write(values = intValues(layer), position = index(tile), value = value.raw)

  def get(layer: TileLayer.OfLong, tile: TileCoordinate): Long = longValues(layer)(index(tile))
  def set(layer: TileLayer.OfLong, tile: TileCoordinate, value: Long): Unit =
    write(values = longValues(layer), position = index(tile), value = value)

  def get(layer: TileLayer.OfTick, tile: TileCoordinate): Tick = Tick(longValues(layer)(index(tile)))
  def set(layer: TileLayer.OfTick, tile: TileCoordinate, value: Tick): Unit =
    write(values = longValues(layer), position = index(tile), value = value.value)

  def get(layer: TileLayer.OfEntityId, tile: TileCoordinate): EntityId = EntityId.fromValue(longValues(layer)(index(tile)))
  def set(layer: TileLayer.OfEntityId, tile: TileCoordinate, value: EntityId): Unit =
    write(values = longValues(layer), position = index(tile), value = value.value)

  def get(layer: TileLayer.OfBoolean, tile: TileCoordinate): Boolean = booleanValues(layer)(index(tile))
  def set(layer: TileLayer.OfBoolean, tile: TileCoordinate, value: Boolean): Unit =
    write(values = booleanValues(layer), position = index(tile), value = value)

  def touch(chunk: Int): Unit =
    versions(chunk) += 1L

  def version(chunk: Int): Long = versions(chunk)

  def state: SimulationState.SpaceMap = {
    val positions = rowMajor
    SimulationState.SpaceMap(
      size = size,
      heights = positions.map(heights(_)),
      layers = registry.layers.map {
        case layer: TileLayer.OfInt   => ColumnState.IntValues(layer.name, positions.map(ints(layer.position)(_)))
        case layer: TileLayer.OfFixed =>
          ColumnState.FixedValues(layer.name, positions.map(position => Fixed.fromRaw(ints(layer.position)(position))))
        case layer: TileLayer.OfLong => ColumnState.LongValues(layer.name, positions.map(longs(layer.position)(_)))
        case layer: TileLayer.OfTick =>
          ColumnState.TickValues(layer.name, positions.map(position => Tick(longs(layer.position)(position))))
        case layer: TileLayer.OfEntityId =>
          ColumnState.EntityIdValues(layer.name, positions.map(position => EntityId.fromValue(longs(layer.position)(position))))
        case layer: TileLayer.OfBoolean => ColumnState.BooleanValues(layer.name, positions.map(booleans(layer.position)(_)))
      },
      versions = versions.toVector
    )
  }

  private def rowMajor: Vector[Int] =
    MapContent.rowMajor(size).map(index)

  private def index(tile: TileCoordinate): Int =
    MapStore.indexOf(size, tile)

  private def intValues(layer: TileLayer.IntBacked): Array[Int] = {
    require(
      layer.position < registry.ints.size && (registry.ints(layer.position) eq layer),
      s"Tile layer [${layer.name}] is not registered"
    )
    ints(layer.position)
  }

  private def longValues(layer: TileLayer.LongBacked): Array[Long] = {
    require(
      layer.position < registry.longs.size && (registry.longs(layer.position) eq layer),
      s"Tile layer [${layer.name}] is not registered"
    )
    longs(layer.position)
  }

  private def booleanValues(layer: TileLayer.OfBoolean): Array[Boolean] = {
    require(
      layer.position < registry.booleans.size && (registry.booleans(layer.position) eq layer),
      s"Tile layer [${layer.name}] is not registered"
    )
    booleans(layer.position)
  }

  private def write(values: Array[Int], position: Int, value: Int): Unit =
    if (values(position) != value) {
      values(position) = value
      versions(position / MapStore.ChunkTiles) += 1L
    }

  private def write(values: Array[Long], position: Int, value: Long): Unit =
    if (values(position) != value) {
      values(position) = value
      versions(position / MapStore.ChunkTiles) += 1L
    }

  private def write(values: Array[Boolean], position: Int, value: Boolean): Unit =
    if (values(position) != value) {
      values(position) = value
      versions(position / MapStore.ChunkTiles) += 1L
    }

  private def load(heightValues: Vector[Int], layerValues: Vector[ColumnState], complete: Boolean): Unit = {
    val positions = rowMajor
    def fill[A](name: String, values: Vector[A])(assign: (Int, A) => Unit): Unit = {
      require(values.size == positions.size, s"Tile layer [$name] has [${values.size}] values for [${positions.size}] tiles")
      positions.lazyZip(values).foreach(assign)
    }
    fill(LayerRegistry.Height, heightValues)(heights(_) = _)
    val declared = registry.layers.map(_.name).sorted
    val provided = layerValues.map(_.name).sorted
    require(
      provided == provided.distinct && provided.forall(declared.contains) && (!complete || provided == declared),
      s"Tile layers [${provided.mkString(", ")}] do not match the tile layers [${declared.mkString(", ")}]"
    )
    layerValues.foreach { values =>
      registry.layers.find(_.name == values.name).foreach { layer =>
        (layer, values) match {
          case (layer: TileLayer.OfInt, ColumnState.IntValues(name, values)) => fill(name, values)(ints(layer.position)(_) = _)
          case (layer: TileLayer.OfFixed, ColumnState.FixedValues(name, values)) =>
            fill(name, values.map(_.raw))(ints(layer.position)(_) = _)
          case (layer: TileLayer.OfLong, ColumnState.LongValues(name, values)) =>
            fill(name, values)(longs(layer.position)(_) = _)
          case (layer: TileLayer.OfTick, ColumnState.TickValues(name, values)) =>
            fill(name, values.map(_.value))(longs(layer.position)(_) = _)
          case (layer: TileLayer.OfEntityId, ColumnState.EntityIdValues(name, values)) =>
            fill(name, values.map(_.value))(longs(layer.position)(_) = _)
          case (layer: TileLayer.OfBoolean, ColumnState.BooleanValues(name, values)) =>
            fill(name, values)(booleans(layer.position)(_) = _)
          case (layer, values) =>
            throw IllegalArgumentException(
              s"Tile layer [${layer.name}] does not match the provided kind [${values.productPrefix}]"
            )
        }
      }
    }
  }

  private def restore(state: SimulationState.SpaceMap): Unit = {
    load(heightValues = state.heights, layerValues = state.layers, complete = true)
    require(
      state.versions.size == size.chunkCount,
      s"Map has [${state.versions.size}] chunk versions for [${size.chunkCount}] chunks"
    )
    require(
      state.versions.forall(_ >= 0L),
      s"Chunk versions must not be negative but [${state.versions.mkString(", ")}] provided"
    )
    state.versions.copyToArray(versions): Unit
  }
}

object MapStore {
  val ChunkTiles: Int = MapSize.ChunkSize * MapSize.ChunkSize

  def indexOf(size: MapSize, tile: TileCoordinate): Int =
    size.chunkIndex(tile) * ChunkTiles + tile.indexInChunk

  def around(size: MapSize, tile: TileCoordinate, margin: Int): TileRectangle = {
    val left = Math.max(0, tile.x - margin)
    val top = Math.max(0, tile.y - margin)
    TileRectangle(
      origin = TileCoordinate(x = left, y = top),
      width = (Math.min(size.width.toLong, tile.x.toLong + margin + 1L) - left).toInt,
      height = (Math.min(size.height.toLong, tile.y.toLong + margin + 1L) - top).toInt
    )
  }

  def apply(content: MapContent, registry: LayerRegistry): MapStore = {
    val store = new MapStore(content.size, registry)
    store.load(heightValues = content.heights, layerValues = content.layers, complete = false)
    store
  }

  def restore(state: SimulationState.SpaceMap, registry: LayerRegistry): MapStore = {
    val store = new MapStore(state.size, registry)
    store.restore(state)
    store
  }
}
