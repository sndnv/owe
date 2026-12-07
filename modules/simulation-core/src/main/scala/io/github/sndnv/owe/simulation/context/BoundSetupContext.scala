package io.github.sndnv.owe.simulation.context

import io.github.sndnv.owe.api.core.Fixed
import io.github.sndnv.owe.api.core.SpaceId
import io.github.sndnv.owe.api.core.Tick
import io.github.sndnv.owe.api.entity.EntityId
import io.github.sndnv.owe.api.entity.EntityType
import io.github.sndnv.owe.api.entity.SpawnContext
import io.github.sndnv.owe.api.entity.WakeRequest
import io.github.sndnv.owe.api.entity.column.Column
import io.github.sndnv.owe.api.entity.column.ColumnWriter
import io.github.sndnv.owe.api.map.TileCoordinate
import io.github.sndnv.owe.api.map.TileLayer
import io.github.sndnv.owe.api.system.SystemView
import io.github.sndnv.owe.simulation.log.LogSink
import io.github.sndnv.owe.simulation.map.SpaceTiles
import io.github.sndnv.owe.simulation.scheduling.Scheduler
import io.github.sndnv.owe.simulation.store.EntityStore

private[simulation] class BoundSetupContext(
  store: EntityStore,
  scheduler: Scheduler,
  contextSpace: SpaceId,
  spaceTiles: Option[SpaceTiles],
  spawnContext: BoundSpawnContext,
  sink: LogSink
) extends BoundSystemView(store = store, boundSpace = contextSpace, tiles = spaceTiles, sink = sink)
    with SystemView.Setup {
  def bind(tick: Tick): Unit =
    bindTo(tick)

  override def set(column: Column.OfInt, entity: EntityId, value: Int): Unit =
    store.set(column = column, id = writable(column, entity), value = value)
  override def set(column: Column.OfFixed, entity: EntityId, value: Fixed): Unit =
    store.set(column = column, id = writable(column, entity), value = value)
  override def set(column: Column.OfLong, entity: EntityId, value: Long): Unit =
    store.set(column = column, id = writable(column, entity), value = value)
  override def set(column: Column.OfTick, entity: EntityId, value: Tick): Unit =
    store.set(column = column, id = writable(column, entity), value = value)
  override def set(column: Column.OfEntityId, entity: EntityId, value: EntityId): Unit =
    store.set(column = column, id = writable(column, entity), value = value)
  override def set(column: Column.OfBoolean, entity: EntityId, value: Boolean): Unit =
    store.set(column = column, id = writable(column, entity), value = value)

  override def setHeight(tile: TileCoordinate, value: Int): Unit = boundTiles.mapStore.setHeight(tile, value)

  override def set(layer: TileLayer.OfInt, tile: TileCoordinate, value: Int): Unit =
    boundTiles.mapStore.set(layer = layer, tile = tile, value = value)
  override def set(layer: TileLayer.OfFixed, tile: TileCoordinate, value: Fixed): Unit =
    boundTiles.mapStore.set(layer = layer, tile = tile, value = value)
  override def set(layer: TileLayer.OfLong, tile: TileCoordinate, value: Long): Unit =
    boundTiles.mapStore.set(layer = layer, tile = tile, value = value)
  override def set(layer: TileLayer.OfTick, tile: TileCoordinate, value: Tick): Unit =
    boundTiles.mapStore.set(layer = layer, tile = tile, value = value)
  override def set(layer: TileLayer.OfEntityId, tile: TileCoordinate, value: EntityId): Unit =
    boundTiles.mapStore.set(layer = layer, tile = tile, value = value)
  override def set(layer: TileLayer.OfBoolean, tile: TileCoordinate, value: Boolean): Unit =
    boundTiles.mapStore.set(layer = layer, tile = tile, value = value)

  override def spawn(entityType: EntityType, wake: WakeRequest)(initializer: SpawnContext => Unit): EntityId = {
    requireBound()
    if (spawnContext.isBound) throw IllegalStateException("Entities cannot be spawned inside a spawn initializer")
    require(entityType.placement.isEmpty, s"Entity type [${entityType.name}] is placeable, so it must be placed, not spawned")
    val id = store.spawn(entityType, contextSpace)
    spawnContext.bind(id)
    try initializer(spawnContext)
    finally spawnContext.unbind()
    scheduler.request(id, wake)
    id
  }

  private def writable(column: Column, entity: EntityId): EntityId = {
    val target = inSpace(entity)
    require(
      column.writer == ColumnWriter.Systems,
      s"Systems cannot write column [${column.owner.name}.${column.name}], which is written by its entities"
    )
    target
  }
}
