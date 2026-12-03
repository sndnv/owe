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
import io.github.sndnv.owe.api.system.SystemView
import io.github.sndnv.owe.simulation.log.LogSink
import io.github.sndnv.owe.simulation.scheduling.Scheduler
import io.github.sndnv.owe.simulation.store.EntityStore

private[simulation] class BoundSetupContext(
  store: EntityStore,
  scheduler: Scheduler,
  contextSpace: SpaceId,
  spawnContext: BoundSpawnContext,
  sink: LogSink
) extends BoundSystemView(store, contextSpace, sink)
    with SystemView.Setup {
  def bind(tick: Tick): Unit =
    bindTo(tick)

  override def set(column: Column.OfInt, entity: EntityId, value: Int): Unit = store.set(column, writable(column, entity), value)
  override def set(column: Column.OfFixed, entity: EntityId, value: Fixed): Unit =
    store.set(column, writable(column, entity), value)
  override def set(column: Column.OfLong, entity: EntityId, value: Long): Unit =
    store.set(column, writable(column, entity), value)
  override def set(column: Column.OfTick, entity: EntityId, value: Tick): Unit =
    store.set(column, writable(column, entity), value)
  override def set(column: Column.OfEntityId, entity: EntityId, value: EntityId): Unit =
    store.set(column, writable(column, entity), value)
  override def set(column: Column.OfBoolean, entity: EntityId, value: Boolean): Unit =
    store.set(column, writable(column, entity), value)

  override def spawn(entityType: EntityType, wake: WakeRequest)(initializer: SpawnContext => Unit): EntityId = {
    requireBound()
    if (spawnContext.isBound) throw IllegalStateException("Entities cannot be spawned inside a spawn initializer")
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
