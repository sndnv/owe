package io.github.sndnv.owe.simulation.tick

import io.github.sndnv.owe.api.core.Tick
import io.github.sndnv.owe.api.entity.EntityId
import io.github.sndnv.owe.api.entity.WakeRequest
import io.github.sndnv.owe.api.movement.MovementStatus

import scala.collection.immutable.SortedSet
import scala.collection.mutable

private[simulation] final class Tracing {
  private var tick: Tick = Tick(0L)
  private var observer: TickObserver = TickObserver.Silent
  private var traced: SortedSet[EntityId] = SortedSet.empty
  private val timers: mutable.ArrayBuffer[TraceEvent] = mutable.ArrayBuffer.empty

  def begin(tick: Tick, observer: TickObserver): Unit = {
    this.tick = tick
    this.observer = observer
    traced = observer.traced
  }

  def sent(envelope: Outbox.Envelope): Unit =
    record(envelope.source)(
      TraceEvent(
        entity = envelope.source,
        kind = TraceEvent.Kind.MessageOut,
        other = envelope.target,
        detail = envelope.message.toString
      )
    )

  def received(envelope: Outbox.Envelope): Unit =
    record(envelope.target)(
      TraceEvent(
        entity = envelope.target,
        kind = TraceEvent.Kind.MessageIn,
        other = envelope.source,
        detail = envelope.message.toString
      )
    )

  def delivered(target: EntityId)(sources: => Seq[EntityId]): Unit =
    if (traced.contains(target))
      sources
        .map(source => if (source.isEmpty) TraceEvent.Reason.Command else TraceEvent.Reason.Message)
        .distinct
        .foreach(reason => observer.trace(tick, TraceEvent(entity = target, kind = TraceEvent.Kind.Wake, reason = Some(reason))))

  def woken(entity: EntityId, reason: TraceEvent.Reason): Unit =
    record(entity)(TraceEvent(entity = entity, kind = TraceEvent.Kind.Wake, reason = Some(reason)))

  def requested(entity: EntityId, wake: WakeRequest): Unit =
    if (wake.isTimed && traced.contains(entity))
      timers += TraceEvent(
        entity = entity,
        kind = TraceEvent.Kind.Wake,
        reason = Some(TraceEvent.Reason.Timer),
        detail = wake.tick.value.toString
      )

  def flushTimers(): Unit = {
    timers.sortBy(_.entity).foreach(event => observer.trace(tick, event))
    timers.clear()
  }

  def moved(walker: EntityId)(status: => MovementStatus): Unit =
    record(walker)(
      TraceEvent(
        entity = walker,
        kind = TraceEvent.Kind.Wake,
        reason = Some(Tracing.reasonOf(status = status, otherwise = TraceEvent.Reason.Step))
      )
    )

  def queued(walker: EntityId)(detail: => String): Unit =
    record(walker)(TraceEvent(entity = walker, kind = TraceEvent.Kind.PathQueued, detail = detail))

  def served(walker: EntityId)(status: => MovementStatus): Unit =
    if (traced.contains(walker)) {
      val found = status
      observer.trace(tick, TraceEvent(entity = walker, kind = TraceEvent.Kind.PathServed, detail = found.toString))
      woken(entity = walker, reason = Tracing.reasonOf(status = found, otherwise = TraceEvent.Reason.PathReady))
    }

  def spawned(source: EntityId, spawned: EntityId, typeName: String): Unit =
    record(source)(TraceEvent(entity = source, kind = TraceEvent.Kind.Spawned, other = spawned, detail = typeName))

  def despawned(entity: EntityId): Unit =
    record(entity)(TraceEvent(entity = entity, kind = TraceEvent.Kind.Despawned))

  private def record(entity: EntityId)(event: => TraceEvent): Unit =
    if (traced.contains(entity)) observer.trace(tick, event)
}

private[simulation] object Tracing {
  private def reasonOf(status: MovementStatus, otherwise: TraceEvent.Reason): TraceEvent.Reason =
    status match {
      case MovementStatus.Arrived  => TraceEvent.Reason.Arrived
      case MovementStatus.Failed   => TraceEvent.Reason.Failed
      case MovementStatus.GoalLost => TraceEvent.Reason.GoalLost
      case MovementStatus.RoadLost => TraceEvent.Reason.RoadLost
      case _                       => otherwise
    }
}
