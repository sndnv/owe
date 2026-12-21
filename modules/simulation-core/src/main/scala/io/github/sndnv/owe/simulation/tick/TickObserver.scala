package io.github.sndnv.owe.simulation.tick

import io.github.sndnv.owe.api.core.SpaceId
import io.github.sndnv.owe.api.core.Tick
import io.github.sndnv.owe.api.entity.EntityId

import scala.collection.immutable.SortedSet

trait TickObserver {
  def started(space: SpaceId, stage: TickStage): Unit

  def finished(space: SpaceId, stage: TickStage, count: Int): Unit

  def traced: SortedSet[EntityId] = SortedSet.empty

  def trace(tick: Tick, event: TraceEvent): Unit = ()
}

object TickObserver {
  val Silent: TickObserver = new TickObserver {
    override def started(space: SpaceId, stage: TickStage): Unit = ()

    override def finished(space: SpaceId, stage: TickStage, count: Int): Unit = ()
  }
}
