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
import io.github.sndnv.owe.api.placement.SplitPart
import io.github.sndnv.owe.api.random.RandomPurpose
import io.github.sndnv.owe.api.system.SystemView
import io.github.sndnv.owe.simulation.log.LogSink
import io.github.sndnv.owe.simulation.map.SpaceTiles
import io.github.sndnv.owe.simulation.store.EntityStore
import io.github.sndnv.owe.simulation.tick.Outbox

private[simulation] final class BoundUpdateContext(
  store: EntityStore,
  spaceTiles: Option[SpaceTiles],
  seed: Long,
  purposes: Seq[RandomPurpose],
  sink: LogSink
) extends BoundEntityContext(
      store = store,
      tiles = spaceTiles,
      seed = seed,
      stage = BoundUpdateContext.Stage,
      purposes = purposes,
      sink = sink
    )
    with EntityContext.Update {
  private var boundPhase: Phase = Phase.Terrain

  def bind(self: EntityId, tick: Tick, space: SpaceId, phase: Phase, outbox: Outbox): Unit = {
    bindTo(self = self, tick = tick, space = space, outbox = outbox)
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
    outbox.messages += Outbox.Envelope(target = target, source = self, sequence = nextSequence(), message = message)
  }

  override def spawn(entityType: EntityType, wake: WakeRequest)(initializer: SpawnContext => Unit): Unit = {
    require(entityType.placement.isEmpty, s"Entity type [${entityType.name}] is placeable, so it must be placed, not spawned")
    outbox.spawns += Outbox.SpawnRequest(
      source = self,
      sequence = nextSequence(),
      entityType = entityType,
      wake = wake,
      initializer = initializer
    )
  }

  override def grow(variant: Int): Unit =
    change(variant = variant, absorbed = Vector.empty, parts = Vector.empty)((_, _) => ())

  override def merge(others: Vector[EntityId], variant: Int)(onMerge: (SystemView, SpawnContext) => Unit): Unit = {
    val current = self
    val entityType = store.typeOf(current)
    require(
      others.nonEmpty && others.distinct.size == others.size && !others.contains(current),
      s"Entity [${current.value}] must merge with distinct other entities but [${others.map(_.value).mkString(", ")}] provided"
    )
    others.foreach { other =>
      require(
        store.isAlive(other) && store.spaceOf(other) == space && (store.typeOf(other) eq entityType),
        s"Entity [${current.value}] cannot merge with entity [${other.value}], which is not a live [${entityType.name}] in space [${space.value}]"
      )
    }
    change(variant = variant, absorbed = others, parts = Vector.empty)(onMerge)
  }

  override def split(variant: Int, parts: Vector[SplitPart])(onSplit: (SystemView, SpawnContext) => Unit): Unit = {
    require(parts.nonEmpty, s"Entity [${self.value}] must split into at least one part")
    change(variant = variant, absorbed = Vector.empty, parts = parts)(onSplit)
  }

  private def change(variant: Int, absorbed: Vector[EntityId], parts: Vector[SplitPart])(
    initializer: (SystemView, SpawnContext) => Unit
  ): Unit = {
    val current = self
    val entityType = store.typeOf(current)
    val variants = entityType.placement match {
      case Some(placement) => placement.variants.size
      case None            =>
        throw IllegalArgumentException(s"Entity type [${entityType.name}] is not placeable, so its footprint cannot change")
    }
    val requested = variant +: parts.map(_.variant)
    require(
      requested.forall(found => found >= 0 && found < variants),
      s"Variants of entity [${current.value}] must be in [0, $variants) but [${requested.mkString(", ")}] provided"
    )
    outbox.changes += Outbox.FootprintChange(
      initiator = current,
      sequence = nextSequence(),
      variant = variant,
      absorbed = absorbed,
      parts = parts,
      initializer = initializer
    )
  }

  private def readable(column: Column, entity: EntityId): EntityId = {
    val current = self
    require(
      entity == current || store.spaceOf(entity) == space,
      s"Entity [${current.value}] cannot read entity [${entity.value}] in another space"
    )
    require(
      entity == current || column.writer != ColumnWriter.Entity || store.typeOf(entity).phase != boundPhase,
      s"Entity [${current.value}] cannot read entity [${entity.value}], which is updated in the same phase [$boundPhase]"
    )
    entity
  }
}

private[simulation] object BoundUpdateContext {
  val Stage: Int = 0
}
