package io.github.sndnv.owe.simulation

import io.github.sndnv.owe.api.core.FactionId
import io.github.sndnv.owe.api.core.SpaceId
import io.github.sndnv.owe.api.entity.EntityId

final case class SimulationCaches(spaces: Vector[SimulationCaches.Space])

object SimulationCaches {
  final case class Space(
    space: SpaceId,
    occupants: Vector[EntityId],
    index: Vector[(Int, String, EntityId)],
    factions: Vector[(Int, FactionId, Int)],
    effects: Vector[Vector[Int]],
    children: Vector[(EntityId, Int, EntityId)]
  )
}
