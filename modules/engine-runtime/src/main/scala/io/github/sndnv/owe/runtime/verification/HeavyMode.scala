package io.github.sndnv.owe.runtime.verification

import io.github.sndnv.owe.api.module.GameModule
import io.github.sndnv.owe.runtime.save.SaveFormat
import io.github.sndnv.owe.simulation.Simulation
import io.github.sndnv.owe.simulation.SimulationCaches
import io.github.sndnv.owe.simulation.SimulationSettings

final class HeavyMode(format: SaveFormat, module: () => GameModule, settings: SimulationSettings, interval: Long) {
  require(interval > 0L, s"Heavy mode interval must be positive but [$interval] provided")

  def check(simulation: Simulation): Simulation =
    if (simulation.tick.value % interval != 0L) simulation
    else {
      val loaded = format.read(bytes = format.write(simulation), module = module(), settings = settings).simulation
      Divergence.between(Checksums.of(simulation), Checksums.of(loaded)) match {
        case Some(divergence) =>
          throw IllegalStateException(
            s"A save round trip changed [${divergence.subsystems.mkString(", ")}] at tick [${divergence.tick.value}]"
          )
        case None =>
          val changed = differences(simulation.caches(), loaded.caches())
          if (changed.nonEmpty)
            throw IllegalStateException(
              s"A save round trip changed the derived caches [${changed.mkString(", ")}] at tick [${simulation.tick.value}]"
            )
          loaded
      }
    }

  private def differences(original: SimulationCaches, copy: SimulationCaches): Vector[String] =
    original.spaces.zip(copy.spaces).flatMap { (before, after) =>
      before.productElementNames
        .zip(before.productIterator)
        .zip(after.productIterator)
        .collect { case ((name, value), other) if value != other => s"space/${before.space.value}/$name" }
        .toVector
    }
}
