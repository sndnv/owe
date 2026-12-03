package io.github.sndnv.owe.simulation.context

import io.github.sndnv.owe.api.core.Fixed
import io.github.sndnv.owe.api.core.SpaceId
import io.github.sndnv.owe.api.core.Tick
import io.github.sndnv.owe.api.entity.EntityContext
import io.github.sndnv.owe.api.entity.EntityId
import io.github.sndnv.owe.api.entity.EntityType
import io.github.sndnv.owe.api.entity.Message
import io.github.sndnv.owe.api.entity.Phase
import io.github.sndnv.owe.api.entity.SpawnContext
import io.github.sndnv.owe.api.entity.WakeRequest
import io.github.sndnv.owe.api.entity.column.Column
import io.github.sndnv.owe.api.entity.column.ColumnWriter
import io.github.sndnv.owe.api.random.RandomPurpose
import io.github.sndnv.owe.simulation.log.LogSink
import io.github.sndnv.owe.simulation.store.EntityStore
import io.github.sndnv.owe.simulation.tick.Outbox

private[simulation] final class BoundUpdateContext(store: EntityStore, seed: Long, purposes: Seq[RandomPurpose], sink: LogSink)
    extends BoundEntityContext(store, seed, stage = BoundUpdateContext.Stage, purposes, sink)
    with EntityContext.Update {
  private var boundPhase: Phase = Phase.Terrain

  def bind(self: EntityId, tick: Tick, space: SpaceId, phase: Phase, outbox: Outbox): Unit = {
    bindTo(self, tick, space, outbox)
    boundPhase = phase
  }

  override def get(column: Column.OfInt, entity: EntityId): Int = store.get(column, readable(column, entity))
  override def get(column: Column.OfFixed, entity: EntityId): Fixed = store.get(column, readable(column, entity))
  override def get(column: Column.OfLong, entity: EntityId): Long = store.get(column, readable(column, entity))
  override def get(column: Column.OfTick, entity: EntityId): Tick = store.get(column, readable(column, entity))
  override def get(column: Column.OfEntityId, entity: EntityId): EntityId = store.get(column, readable(column, entity))
  override def get(column: Column.OfBoolean, entity: EntityId): Boolean = store.get(column, readable(column, entity))

  override def isAlive(entity: EntityId): Boolean = {
    requireBound()
    store.isAlive(entity) && store.spaceOf(entity) == space
  }

  override def send(target: EntityId, message: Message): Unit = {
    require(
      !store.isAlive(target) || store.spaceOf(target) == space,
      s"Entity [${self.value}] cannot send messages to entity [${target.value}] in another space"
    )
    outbox.messages += Outbox.Envelope(target, self, nextSequence(), message)
  }

  override def spawn(entityType: EntityType, wake: WakeRequest)(initializer: SpawnContext => Unit): Unit =
    outbox.spawns += Outbox.SpawnRequest(self, nextSequence(), entityType, wake, initializer)

  private def readable(column: Column, entity: EntityId): EntityId = {
    val current = self
    require(
      entity == current || store.spaceOf(entity) == space,
      s"Entity [${current.value}] cannot read entity [${entity.value}] in another space"
    )
    require(
      entity == current || column.writer == ColumnWriter.Systems || store.typeOf(entity).phase != boundPhase,
      s"Entity [${current.value}] cannot read entity [${entity.value}], which is updated in the same phase [$boundPhase]"
    )
    entity
  }
}

private[simulation] object BoundUpdateContext {
  val Stage: Int = 0
}
