package io.github.sndnv.owe.simulation.tick

import io.github.sndnv.owe.api.entity.EntityId
import io.github.sndnv.owe.api.entity.EntityType
import io.github.sndnv.owe.api.entity.Message
import io.github.sndnv.owe.api.entity.SpawnContext
import io.github.sndnv.owe.api.entity.WakeRequest
import io.github.sndnv.owe.api.event.Event
import io.github.sndnv.owe.simulation.scheduling.LongBuffer

import scala.collection.mutable

private[simulation] final class Outbox {
  val messages: mutable.ArrayBuffer[Outbox.Envelope] = mutable.ArrayBuffer.empty
  val spawns: mutable.ArrayBuffer[Outbox.SpawnRequest] = mutable.ArrayBuffer.empty
  val despawns: mutable.ArrayBuffer[EntityId] = mutable.ArrayBuffer.empty
  val events: mutable.ArrayBuffer[Outbox.EventRecord] = mutable.ArrayBuffer.empty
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
    wakeIds.clear()
    wakeRequests.clear()
  }
}

private[simulation] object Outbox {
  final case class Envelope(target: EntityId, source: EntityId, sequence: Int, message: Message)

  final case class EventRecord(source: EntityId, sequence: Int, event: Event)

  final case class SpawnRequest(
    source: EntityId,
    sequence: Int,
    entityType: EntityType,
    wake: WakeRequest,
    initializer: SpawnContext => Unit
  )
}
