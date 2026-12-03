package io.github.sndnv.owe.game.testbed

import io.github.sndnv.owe.api.entity.EntityId
import io.github.sndnv.owe.api.event.Event

object TestbedEvents {
  final case class PopulationChanged(city: EntityId, delta: Int) extends Event

  final case class CensusTaken(city: EntityId, population: Int) extends Event

  final case class MilestoneReached(city: EntityId, milestone: Int) extends Event
}
