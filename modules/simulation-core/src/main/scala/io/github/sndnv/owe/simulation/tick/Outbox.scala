package io.github.sndnv.owe.simulation.tick

import io.github.sndnv.owe.api.entity.EntityId
import io.github.sndnv.owe.api.entity.EntityType
import io.github.sndnv.owe.api.entity.Message
import io.github.sndnv.owe.api.entity.SpawnContext
import io.github.sndnv.owe.api.entity.WakeRequest
import io.github.sndnv.owe.api.event.Event
import io.github.sndnv.owe.api.movement.Goal
import io.github.sndnv.owe.api.movement.Hub
import io.github.sndnv.owe.api.movement.Roaming
import io.github.sndnv.owe.api.placement.SplitPart
import io.github.sndnv.owe.api.system.SystemView
import io.github.sndnv.owe.simulation.scheduling.LongBuffer

import scala.collection.mutable

private[simulation] final class Outbox {
  val messages: mutable.ArrayBuffer[Outbox.Envelope] = mutable.ArrayBuffer.empty
  val spawns: mutable.ArrayBuffer[Outbox.SpawnRequest] = mutable.ArrayBuffer.empty
  val despawns: mutable.ArrayBuffer[EntityId] = mutable.ArrayBuffer.empty
  val events: mutable.ArrayBuffer[Outbox.EventRecord] = mutable.ArrayBuffer.empty
  val changes: mutable.ArrayBuffer[Outbox.FootprintChange] = mutable.ArrayBuffer.empty
  val movements: mutable.ArrayBuffer[Outbox.MovementRequest] = mutable.ArrayBuffer.empty
  val hubs: mutable.ArrayBuffer[Outbox.HubChange] = mutable.ArrayBuffer.empty
  val stamps: mutable.ArrayBuffer[Outbox.Stamp] = mutable.ArrayBuffer.empty
  val wakeIds: LongBuffer = LongBuffer(initialCapacity = 16)
  val wakeRequests: LongBuffer = LongBuffer(initialCapacity = 16)

  def addWake(id: EntityId, wake: WakeRequest): Unit = {
    wakeIds.add(id.value)
    wakeRequests.add(wake.value)
  }

  def clear(): Unit = {
    messages.clear()
    spawns.clear()
    despawns.clear()
    events.clear()
    changes.clear()
    movements.clear()
    hubs.clear()
    stamps.clear()
    wakeIds.clear()
    wakeRequests.clear()
  }
}

private[simulation] object Outbox {
  final case class Envelope(target: EntityId, source: EntityId, sequence: Int, message: Message)

  object Envelope {
    given Ordering[Envelope] = (a: Envelope, b: Envelope) => {
      val byTarget = EntityId.compare(a.target, b.target)
      if (byTarget != 0) byTarget
      else {
        val bySource = EntityId.compare(a.source, b.source)
        if (bySource != 0) bySource else Integer.compare(a.sequence, b.sequence)
      }
    }
  }

  final case class EventRecord(source: EntityId, sequence: Int, event: Event)

  final case class SpawnRequest(
    source: EntityId,
    sequence: Int,
    entityType: EntityType,
    wake: WakeRequest,
    initializer: SpawnContext => Unit
  )

  sealed trait MovementRequest {
    def walker: EntityId
    def sequence: Int
  }

  object MovementRequest {
    final case class Route(walker: EntityId, sequence: Int, goal: Goal, priority: Int, shared: Boolean) extends MovementRequest

    final case class Roam(walker: EntityId, sequence: Int, roaming: Roaming, home: EntityId, priority: Int)
        extends MovementRequest
  }

  final case class HubChange(hub: Hub, sequence: Int, declared: Boolean)

  final case class Stamp(walker: EntityId, sequence: Int, write: () => Unit)

  final case class FootprintChange(
    initiator: EntityId,
    sequence: Int,
    variant: Int,
    absorbed: Vector[EntityId],
    parts: Vector[SplitPart],
    initializer: (SystemView, SpawnContext) => Unit
  )
}
