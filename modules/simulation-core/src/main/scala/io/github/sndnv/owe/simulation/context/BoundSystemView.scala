package io.github.sndnv.owe.simulation.context

import io.github.sndnv.owe.api.core.Fixed
import io.github.sndnv.owe.api.core.SpaceId
import io.github.sndnv.owe.api.core.Tick
import io.github.sndnv.owe.api.entity.EntityId
import io.github.sndnv.owe.api.entity.EntityType
import io.github.sndnv.owe.api.entity.column.Column
import io.github.sndnv.owe.api.log.LogLevel
import io.github.sndnv.owe.api.log.SimulationLog
import io.github.sndnv.owe.api.system.SystemView
import io.github.sndnv.owe.simulation.log.LogSink
import io.github.sndnv.owe.simulation.map.SpaceTiles
import io.github.sndnv.owe.simulation.store.EntityStore

private[simulation] abstract class BoundSystemView(
  store: EntityStore,
  boundSpace: SpaceId,
  protected val tiles: Option[SpaceTiles],
  sink: LogSink
) extends SystemView
    with BoundMapReads {
  private var bound: Boolean = false
  private var boundTick: Tick = Tick(0L)

  override val log: SimulationLog = new SimulationLog {
    override protected def enabled(level: LogLevel): Boolean = {
      requireBound()
      sink.enabled(level)
    }

    override protected def write(level: LogLevel, message: String): Unit =
      sink.write(level = level, tick = tick, space = space, entity = EntityId.Empty, message = message)
  }

  def unbind(): Unit =
    bound = false

  override def tick: Tick = {
    requireBound()
    boundTick
  }

  override def space: SpaceId = {
    requireBound()
    boundSpace
  }

  override def get(column: Column.OfInt, entity: EntityId): Int = store.get(column, inSpace(entity))
  override def get(column: Column.OfFixed, entity: EntityId): Fixed = store.get(column, inSpace(entity))
  override def get(column: Column.OfLong, entity: EntityId): Long = store.get(column, inSpace(entity))
  override def get(column: Column.OfTick, entity: EntityId): Tick = store.get(column, inSpace(entity))
  override def get(column: Column.OfEntityId, entity: EntityId): EntityId = store.get(column, inSpace(entity))
  override def get(column: Column.OfBoolean, entity: EntityId): Boolean = store.get(column, inSpace(entity))

  override def isAlive(entity: EntityId): Boolean = {
    requireBound()
    store.isAlive(entity) && store.spaceOf(entity) == boundSpace
  }

  override def typeOf(entity: EntityId): EntityType =
    store.typeOf(inSpace(entity))

  override def count(entityType: EntityType): Int = {
    requireBound()
    store.count(entityType, boundSpace)
  }

  override def foreach(entityType: EntityType)(visit: EntityId => Unit): Unit = {
    requireBound()
    store.foreach(entityType, boundSpace)(visit)
  }

  protected def bindTo(tick: Tick): Unit = {
    bound = true
    boundTick = tick
  }

  protected def inSpace(entity: EntityId): EntityId = {
    requireBound()
    require(store.spaceOf(entity) == boundSpace, s"Entity [${entity.value}] is not in space [${boundSpace.value}]")
    entity
  }

  protected def requireBound(): Unit =
    if (!bound) throw IllegalStateException("Context used outside of the callback it was provided to")
}
