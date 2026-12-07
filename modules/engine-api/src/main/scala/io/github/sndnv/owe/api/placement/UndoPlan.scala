package io.github.sndnv.owe.api.placement

import io.github.sndnv.owe.api.core.Tick
import io.github.sndnv.owe.api.entity.EntityId
import io.github.sndnv.owe.api.input.PlayerId

final case class UndoPlan(
  player: PlayerId,
  sequence: Long,
  tick: Tick,
  price: Long,
  removing: Vector[EntityId],
  restoring: Vector[Candidate]
)
