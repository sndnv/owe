package io.github.sndnv.owe.api.system

import io.github.sndnv.owe.api.core.Tick

abstract class SimulationSystem[R](val name: String, val stage: SystemStage, val cadence: Long, val offset: Long) {
  require(cadence > 0L, s"System cadence must be positive but [$cadence] provided")
  require(offset >= 0L && offset < cadence, s"System offset must be in [0, $cadence) but [$offset] provided")

  def compute(context: SystemView.Compute): R

  def commit(context: SystemView.Commit, result: R): Unit

  final def isDue(tick: Tick): Boolean = tick.value % cadence == offset
}
