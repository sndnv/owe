package io.github.sndnv.owe.api.input

import io.github.sndnv.owe.api.map.TileCoordinate

enum Outcome {
  case Accepted
  case Partial(skipped: Vector[TileCoordinate])
  case Rejected(rejection: Rejection)
}
