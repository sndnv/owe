package io.github.sndnv.owe.api.input

import io.github.sndnv.owe.api.core.SpaceId
import io.github.sndnv.owe.api.core.Tick

final case class InputAction(tick: Tick, player: PlayerId, sequence: Long, space: SpaceId, payload: Payload)
