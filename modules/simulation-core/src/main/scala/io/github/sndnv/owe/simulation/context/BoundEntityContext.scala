package io.github.sndnv.owe.simulation.context

import io.github.sndnv.owe.api.core.Fixed
import io.github.sndnv.owe.api.core.SpaceId
import io.github.sndnv.owe.api.core.Tick
import io.github.sndnv.owe.api.entity.EntityContext
import io.github.sndnv.owe.api.entity.EntityId
import io.github.sndnv.owe.api.entity.column.Column
import io.github.sndnv.owe.api.entity.column.ColumnWriter
import io.github.sndnv.owe.api.event.Event
import io.github.sndnv.owe.api.log.LogLevel
import io.github.sndnv.owe.api.log.SimulationLog
import io.github.sndnv.owe.api.random.RandomPurpose
import io.github.sndnv.owe.api.random.RandomStream
import io.github.sndnv.owe.simulation.log.LogSink
import io.github.sndnv.owe.simulation.map.SpaceTiles
import io.github.sndnv.owe.simulation.random.RandomStreams
import io.github.sndnv.owe.simulation.store.EntityStore
import io.github.sndnv.owe.simulation.tick.Outbox

private[simulation] abstract class BoundEntityContext(
  store: EntityStore,
  protected val tiles: Option[SpaceTiles],
  seed: Long,
  stage: Int,
  purposes: Seq[RandomPurpose],
  sink: LogSink
) extends EntityContext
    with BoundMapReads {
  private var bound: Boolean = false
  private var boundSelf: EntityId = EntityId.Empty
  private var boundTick: Tick = Tick(0L)
  private var boundSpace: SpaceId = SpaceId(0)
  private var boundOutbox: Outbox = Outbox()
  private var sequence: Int = 0
  private val streams: RandomStreams = RandomStreams(seed, purposes)

  def unbind(): Unit =
    bound = false

  override def self: EntityId = {
    requireBound()
    boundSelf
  }

  override def tick: Tick = {
    requireBound()
    boundTick
  }

  override def space: SpaceId = {
    requireBound()
    boundSpace
  }

  override def get(column: Column.OfInt): Int = store.get(column, self)
  override def get(column: Column.OfFixed): Fixed = store.get(column, self)
  override def get(column: Column.OfLong): Long = store.get(column, self)
  override def get(column: Column.OfTick): Tick = store.get(column, self)
  override def get(column: Column.OfEntityId): EntityId = store.get(column, self)
  override def get(column: Column.OfBoolean): Boolean = store.get(column, self)

  override def set(column: Column.OfInt, value: Int): Unit = store.set(column = column, id = writable(column), value = value)
  override def set(column: Column.OfFixed, value: Fixed): Unit = store.set(column = column, id = writable(column), value = value)
  override def set(column: Column.OfLong, value: Long): Unit = store.set(column = column, id = writable(column), value = value)
  override def set(column: Column.OfTick, value: Tick): Unit = store.set(column = column, id = writable(column), value = value)
  override def set(column: Column.OfEntityId, value: EntityId): Unit =
    store.set(column = column, id = writable(column), value = value)
  override def set(column: Column.OfBoolean, value: Boolean): Unit =
    store.set(column = column, id = writable(column), value = value)

  override def random(purpose: RandomPurpose): RandomStream = {
    requireBound()
    streams.get(purpose)
  }

  override def despawn(): Unit =
    outbox.despawns += self

  override def emit(event: Event): Unit =
    outbox.events += Outbox.EventRecord(source = self, sequence = nextSequence(), event = event)

  override val log: SimulationLog = new SimulationLog {
    override protected def enabled(level: LogLevel): Boolean = {
      requireBound()
      sink.enabled(level)
    }

    override protected def write(level: LogLevel, message: String): Unit =
      sink.write(level = level, tick = tick, space = space, entity = self, message = message)
  }

  protected def bindTo(self: EntityId, tick: Tick, space: SpaceId, outbox: Outbox): Unit = {
    bound = true
    boundSelf = self
    boundTick = tick
    boundSpace = space
    boundOutbox = outbox
    sequence = 0
    streams.reset(tick = tick, subject = self.value, stage = stage)
  }

  protected def outbox: Outbox = {
    requireBound()
    boundOutbox
  }

  protected def nextSequence(): Int = {
    sequence += 1
    sequence - 1
  }

  protected def requireBound(): Unit =
    if (!bound) throw IllegalStateException("Context used outside of the callback it was provided to")

  private def writable(column: Column): EntityId = {
    val current = self
    require(
      column.writer == ColumnWriter.Entity,
      s"Entity [${current.value}] cannot write column [${column.owner.name}.${column.name}], which is written by systems"
    )
    current
  }
}
