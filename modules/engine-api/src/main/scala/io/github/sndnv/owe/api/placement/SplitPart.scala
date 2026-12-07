package io.github.sndnv.owe.api.placement

import io.github.sndnv.owe.api.entity.SpawnContext
import io.github.sndnv.owe.api.entity.WakeRequest
import io.github.sndnv.owe.api.map.TileCoordinate
import io.github.sndnv.owe.api.system.SystemView

final case class SplitPart(
  origin: TileCoordinate,
  variant: Int,
  wake: WakeRequest,
  initializer: (SystemView, SpawnContext) => Unit
)
