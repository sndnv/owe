package io.github.sndnv.owe.api.placement

import io.github.sndnv.owe.api.core.FactionId
import io.github.sndnv.owe.api.entity.EntityId
import io.github.sndnv.owe.api.map.Orientation
import io.github.sndnv.owe.api.map.TileCoordinate
import io.github.sndnv.owe.api.map.TileRectangle

final case class Placed(
  origin: TileCoordinate,
  orientation: Orientation,
  variant: Int,
  faction: FactionId,
  area: TileRectangle,
  parent: EntityId,
  slot: Int
)
