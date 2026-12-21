package io.github.sndnv.owe.runtime.loop

import io.github.sndnv.owe.api.core.Tick
import io.github.sndnv.owe.api.input.InputAction
import io.github.sndnv.owe.api.module.GameModule
import io.github.sndnv.owe.runtime.save.SaveFormat
import io.github.sndnv.owe.simulation.Simulation
import io.github.sndnv.owe.simulation.SimulationSettings

import scala.collection.mutable

final class Checkpoints(format: SaveFormat, module: () => GameModule, settings: SimulationSettings) {
  private val saves: mutable.TreeMap[Long, Array[Byte]] = mutable.TreeMap.empty
  private val log: mutable.TreeMap[Long, mutable.ArrayBuffer[Vector[InputAction]]] = mutable.TreeMap.empty

  def ticks: Vector[Tick] = saves.keys.map(Tick(_)).toVector

  def take(simulation: Simulation): Unit = saves.update(simulation.tick.value, format.write(simulation))

  def record(tick: Tick, inputs: Vector[InputAction]): Unit =
    if (saves.nonEmpty) log.getOrElseUpdate(tick.value, mutable.ArrayBuffer.empty) += inputs: Unit

  def restore(target: Tick): Option[Simulation] =
    saves.rangeTo(target.value).lastOption.map { (start, bytes) =>
      val simulation = format.read(bytes = bytes, module = module(), settings = settings).simulation
      (start until target.value).foreach { tick =>
        log.get(tick).foreach(_.foreach(batch => simulation.submit(batch): Unit))
        simulation.step()
      }
      saves.filterInPlace((tick, _) => tick <= target.value)
      log.filterInPlace((tick, _) => tick < target.value)
      simulation
    }

  private[loop] def recordedBatches: Int = log.values.map(_.size).sum
}
