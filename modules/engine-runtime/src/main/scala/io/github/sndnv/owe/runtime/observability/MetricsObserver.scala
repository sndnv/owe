package io.github.sndnv.owe.runtime.observability

import io.github.sndnv.owe.api.core.SpaceId
import io.github.sndnv.owe.api.core.Tick
import io.github.sndnv.owe.api.entity.EntityId
import io.github.sndnv.owe.simulation.Simulation
import io.github.sndnv.owe.simulation.tick.TickObserver
import io.github.sndnv.owe.simulation.tick.TickStage
import io.github.sndnv.owe.simulation.tick.TraceEvent

import scala.collection.immutable.SortedSet
import scala.collection.mutable

private[runtime] final class MetricsObserver(clock: () => Long) extends TickObserver {
  private val stages: mutable.ArrayBuffer[TickMetrics.Stage] = mutable.ArrayBuffer.empty
  private var tick: Long = 0L
  private var inputs: Int = 0
  private var inputsNanos: Long = 0L
  private var stageStart: Long = 0L
  private var stageEvent: StageEvent = StageEvent()
  private var watching: SortedSet[EntityId] = SortedSet.empty
  private val events: mutable.ArrayBuffer[TraceEvent] = mutable.ArrayBuffer.empty

  def watch(entities: SortedSet[EntityId]): Unit = watching = entities

  def traces(): Vector[TraceEvent] = {
    val collected = events.toVector
    events.clear()
    collected
  }

  def applied(count: Int, nanos: Long): Unit = {
    inputs += count
    inputsNanos += nanos
  }

  def reset(): Unit = {
    inputs = 0
    inputsNanos = 0L
  }

  def step(simulation: Simulation): TickMetrics = {
    tick = simulation.tick.value
    val event = TickEvent()
    event.begin()
    val start = clock()
    simulation.step(this)
    val stepNanos = clock() - start
    event.tick = tick
    event.inputs = inputs
    event.commit()
    val metrics = TickMetrics(
      tick = Tick(tick),
      inputs = inputs,
      inputsNanos = inputsNanos,
      stepNanos = stepNanos,
      stages = stages.toVector
    )
    stages.clear()
    reset()
    metrics
  }

  override def started(space: SpaceId, stage: TickStage): Unit = {
    stageEvent = StageEvent()
    stageEvent.begin()
    stageStart = clock()
  }

  override def finished(space: SpaceId, stage: TickStage, count: Int): Unit = {
    stages += TickMetrics.Stage(space = space, stage = stage, nanos = clock() - stageStart, count = count)
    stageEvent.tick = tick
    stageEvent.space = space.value
    stageEvent.stage = stage.toString
    stageEvent.count = count
    stageEvent.commit()
  }

  override def traced: SortedSet[EntityId] = watching

  override def trace(tick: Tick, event: TraceEvent): Unit = events += event: Unit
}
