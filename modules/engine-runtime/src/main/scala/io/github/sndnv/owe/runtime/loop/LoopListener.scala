package io.github.sndnv.owe.runtime.loop

import io.github.sndnv.owe.api.input.InputAction
import io.github.sndnv.owe.api.input.InputResult
import io.github.sndnv.owe.runtime.observability.TickMetrics
import io.github.sndnv.owe.simulation.Simulation

trait LoopListener {
  def submitted(inputs: Seq[InputAction], results: Seq[InputResult]): Unit

  def stepped(simulation: Simulation): Unit

  def measured(metrics: TickMetrics): Unit = ()
}
