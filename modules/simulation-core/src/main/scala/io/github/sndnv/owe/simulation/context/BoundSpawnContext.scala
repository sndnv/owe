package io.github.sndnv.owe.simulation.context

import io.github.sndnv.owe.api.core.Fixed
import io.github.sndnv.owe.api.core.Tick
import io.github.sndnv.owe.api.entity.EntityId
import io.github.sndnv.owe.api.entity.SpawnContext
import io.github.sndnv.owe.api.entity.column.Column
import io.github.sndnv.owe.api.entity.column.ColumnWriter
import io.github.sndnv.owe.simulation.store.EntityStore

private[simulation] final class BoundSpawnContext(store: EntityStore) extends SpawnContext {
  private var bound: Boolean = false
  private var boundSelf: EntityId = EntityId.Empty

  def bind(self: EntityId): Unit = {
    bound = true
    boundSelf = self
  }

  def unbind(): Unit =
    bound = false

  def isBound: Boolean = bound

  override def self: EntityId = {
    if (!bound) throw IllegalStateException("Context used outside of the callback it was provided to")
    boundSelf
  }

  override def set(column: Column.OfInt, value: Int): Unit = store.set(column = column, id = writable(column), value = value)
  override def set(column: Column.OfFixed, value: Fixed): Unit = store.set(column = column, id = writable(column), value = value)
  override def set(column: Column.OfLong, value: Long): Unit = store.set(column = column, id = writable(column), value = value)
  override def set(column: Column.OfTick, value: Tick): Unit = store.set(column = column, id = writable(column), value = value)
  override def set(column: Column.OfEntityId, value: EntityId): Unit =
    store.set(column = column, id = writable(column), value = value)
  override def set(column: Column.OfBoolean, value: Boolean): Unit =
    store.set(column = column, id = writable(column), value = value)

  private def writable(column: Column): EntityId = {
    val current = self
    require(
      column.writer != ColumnWriter.Engine,
      s"Spawn initializers cannot write column [${column.owner.name}.${column.name}], which is written by the engine"
    )
    current
  }
}
