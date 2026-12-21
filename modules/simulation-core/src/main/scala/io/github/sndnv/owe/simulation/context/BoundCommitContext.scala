package io.github.sndnv.owe.simulation.context

import io.github.sndnv.owe.api.core.SpaceId
import io.github.sndnv.owe.api.core.Tick
import io.github.sndnv.owe.api.entity.EntityId
import io.github.sndnv.owe.api.event.Event
import io.github.sndnv.owe.api.movement.Hub
import io.github.sndnv.owe.api.system.SystemView
import io.github.sndnv.owe.simulation.log.LogSink
import io.github.sndnv.owe.simulation.map.SpaceTiles
import io.github.sndnv.owe.simulation.scheduling.Scheduler
import io.github.sndnv.owe.simulation.store.EntityStore

import scala.collection.mutable

private[simulation] final class BoundCommitContext(
  store: EntityStore,
  scheduler: Scheduler,
  commitSpace: SpaceId,
  spaceTiles: Option[SpaceTiles],
  spawnContext: BoundSpawnContext,
  sink: LogSink,
  woken: EntityId => Unit
) extends BoundSetupContext(
      store = store,
      scheduler = scheduler,
      contextSpace = commitSpace,
      spaceTiles = spaceTiles,
      spawnContext = spawnContext,
      sink = sink
    )
    with SystemView.Commit {
  private var events: mutable.ArrayBuffer[Event] = mutable.ArrayBuffer.empty
  private var deaths: mutable.ArrayBuffer[EntityId] = mutable.ArrayBuffer.empty
  private var depth: Int = 1

  def bind(tick: Tick, events: mutable.ArrayBuffer[Event], depth: Int, deaths: mutable.ArrayBuffer[EntityId]): Unit = {
    bind(tick)
    this.events = events
    this.depth = depth
    this.deaths = deaths
  }

  override def despawn(entity: EntityId): Unit =
    deaths += inSpace(entity)

  override def wake(entity: EntityId): Unit = {
    val woke = inSpace(entity)
    scheduler.notify(woke)
    woken(woke)
  }

  override def emit(event: Event): Unit = {
    requireBound()
    if (depth > BoundCommitContext.MaxEventDepth)
      throw IllegalStateException(
        s"Event [$event] would be at depth [$depth], which exceeds the maximum of [${BoundCommitContext.MaxEventDepth}]"
      )
    events += event
  }

  override def declareHub(hub: Hub): Unit =
    boundTiles.declareHub(hub)

  override def removeHub(hub: Hub): Unit =
    boundTiles.removeHub(hub)
}

private[simulation] object BoundCommitContext {
  val MaxEventDepth: Int = 8
}
