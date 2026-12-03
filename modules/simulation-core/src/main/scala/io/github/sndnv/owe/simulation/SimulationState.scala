package io.github.sndnv.owe.simulation

import io.github.sndnv.owe.api.core.SpaceId
import io.github.sndnv.owe.api.core.Tick
import io.github.sndnv.owe.api.entity.EntityId
import io.github.sndnv.owe.api.module.migration.EntityTypeState

final case class SimulationState(
  tick: Tick,
  seed: Long,
  allocator: SimulationState.Allocator,
  spaces: Vector[SimulationState.Space],
  entityTypes: Vector[EntityTypeState]
)

object SimulationState {
  final case class Allocator(generations: Vector[Int], free: Vector[Int])

  final case class Space(
    space: SpaceId,
    entities: Vector[EntityId],
    wakes: Vector[(EntityId, Tick)],
    notified: Vector[EntityId]
  )
}
