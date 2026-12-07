package io.github.sndnv.owe.api.input

import io.github.sndnv.owe.api.entity.EntityId
import io.github.sndnv.owe.api.map.Orientation
import io.github.sndnv.owe.api.map.TileCoordinate
import io.github.sndnv.owe.api.map.TileRectangle

enum CoreAction {
  case Place(entityType: String, origin: TileCoordinate, orientation: Option[Orientation], slot: Option[CoreAction.Slot] = None)
  case PlaceLine(entityType: String, from: TileCoordinate, to: TileCoordinate, routing: Routing)
  case PlaceArea(entityType: String, area: TileRectangle)
  case Demolish(area: TileRectangle)
  case Undo(sequence: Long)
}

object CoreAction {
  final case class Slot(parent: EntityId, index: Int)
}
