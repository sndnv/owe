package io.github.sndnv.owe.api.movement

import io.github.sndnv.owe.api.entity.EntityId
import io.github.sndnv.owe.api.map.TileCoordinate

sealed trait Goal

object Goal {
  final case class ToTile(layer: String, tile: TileCoordinate) extends Goal {
    require(layer.nonEmpty, "Goal layers must not be empty")
  }

  final case class ToEntity(entity: EntityId) extends Goal {
    require(!entity.isEmpty, "Goal entities must not be empty")
  }

  final case class BestOf(candidates: Vector[EntityId], maxCost: Long) extends Goal {
    require(
      candidates.nonEmpty && candidates.distinct.size == candidates.size && !candidates.exists(_.isEmpty),
      s"Goal candidates must not be empty, repeated or missing but [${candidates.map(_.value).mkString(", ")}] provided"
    )
    require(maxCost >= 0L, s"Maximum goal cost must not be negative but [$maxCost] provided")
  }
}
