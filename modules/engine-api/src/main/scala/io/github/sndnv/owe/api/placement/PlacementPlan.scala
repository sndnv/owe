package io.github.sndnv.owe.api.placement

import io.github.sndnv.owe.api.entity.EntityType
import io.github.sndnv.owe.api.input.PlayerId
import io.github.sndnv.owe.api.map.TileCoordinate

final case class PlacementPlan(
  player: PlayerId,
  entityType: EntityType,
  placements: Vector[Candidate],
  skipped: Vector[TileCoordinate]
)
