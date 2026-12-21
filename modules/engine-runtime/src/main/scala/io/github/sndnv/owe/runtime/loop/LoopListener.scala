package io.github.sndnv.owe.runtime.loop

import io.github.sndnv.owe.api.core.Tick
import io.github.sndnv.owe.api.entity.EntityId
import io.github.sndnv.owe.api.input.InputAction
import io.github.sndnv.owe.api.input.InputResult
import io.github.sndnv.owe.runtime.observability.TickMetrics
import io.github.sndnv.owe.simulation.Simulation
import io.github.sndnv.owe.simulation.tick.TraceEvent

import scala.collection.immutable.SortedSet

trait LoopListener {
  def submitted(inputs: Seq[InputAction], results: Seq[InputResult]): Unit

  def stepped(simulation: Simulation): Unit

  def measured(metrics: TickMetrics): Unit = ()

  def replayed(simulation: Simulation): Unit = ()

  def changed(state: TickLoop.State): Unit = ()

  def failed(error: Throwable): Unit = ()

  def watched: SortedSet[EntityId] = SortedSet.empty

  def traced(tick: Tick, events: Vector[TraceEvent]): Unit = ()
}
