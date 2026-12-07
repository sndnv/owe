package io.github.sndnv.owe.api.placement

import io.github.sndnv.owe.api.entity.EntityId
import io.github.sndnv.owe.api.input.PlayerId
import io.github.sndnv.owe.api.map.TileRectangle

final case class DemolitionPlan(player: PlayerId, area: TileRectangle, entities: Vector[EntityId])
