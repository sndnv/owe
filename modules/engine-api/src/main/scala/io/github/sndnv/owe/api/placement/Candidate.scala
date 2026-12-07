package io.github.sndnv.owe.api.placement

import io.github.sndnv.owe.api.core.FactionId
import io.github.sndnv.owe.api.entity.EntityId
import io.github.sndnv.owe.api.entity.EntityType
import io.github.sndnv.owe.api.map.Orientation
import io.github.sndnv.owe.api.map.TileCoordinate

final case class Candidate(
  entityType: EntityType,
  origin: TileCoordinate,
  orientation: Orientation,
  variant: Int,
  faction: FactionId,
  attachment: Option[Candidate.Attachment] = None
)

object Candidate {
  final case class Attachment(parent: EntityId, slot: Int)
}
