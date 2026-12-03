package io.github.sndnv.owe.runtime.observability

import io.github.sndnv.owe.api.core.SpaceId
import io.github.sndnv.owe.api.core.Tick
import io.github.sndnv.owe.simulation.tick.TickStage

final case class TickMetrics(tick: Tick, inputs: Int, inputsNanos: Long, stepNanos: Long, stages: Vector[TickMetrics.Stage])

object TickMetrics {
  final case class Stage(space: SpaceId, stage: TickStage, nanos: Long, count: Int)
}
