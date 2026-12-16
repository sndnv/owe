package io.github.sndnv.owe.api.movement

import io.github.sndnv.owe.api.entity.EntityId

final case class Hub(entity: EntityId, layer: String, profile: String, direction: Hub.Direction) {
  require(!entity.isEmpty, "Hub entities must not be empty")
  require(layer.nonEmpty, "Hub layers must not be empty")
  require(profile.nonEmpty, "Hub profiles must not be empty")
}

object Hub {
  enum Direction {
    case To, From
  }
}
