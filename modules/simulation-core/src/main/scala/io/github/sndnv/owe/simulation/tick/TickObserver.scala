package io.github.sndnv.owe.simulation.tick

import io.github.sndnv.owe.api.core.SpaceId

trait TickObserver {
  def started(space: SpaceId, stage: TickStage): Unit

  def finished(space: SpaceId, stage: TickStage, count: Int): Unit
}

object TickObserver {
  val Silent: TickObserver = new TickObserver {
    override def started(space: SpaceId, stage: TickStage): Unit = ()

    override def finished(space: SpaceId, stage: TickStage, count: Int): Unit = ()
  }
}
