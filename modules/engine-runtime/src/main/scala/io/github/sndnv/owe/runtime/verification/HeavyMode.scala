package io.github.sndnv.owe.runtime.verification

import io.github.sndnv.owe.api.module.GameModule
import io.github.sndnv.owe.runtime.save.SaveFormat
import io.github.sndnv.owe.simulation.Simulation
import io.github.sndnv.owe.simulation.SimulationSettings

final class HeavyMode(format: SaveFormat, module: () => GameModule, settings: SimulationSettings, interval: Long) {
  require(interval > 0L, s"Heavy mode interval must be positive but [$interval] provided")

  def check(simulation: Simulation): Simulation =
    if (simulation.tick.value % interval != 0L) simulation
    else {
      val loaded = format.read(format.write(simulation), module(), settings).simulation
      Divergence.between(Checksums.of(simulation), Checksums.of(loaded)) match {
        case Some(divergence) =>
          throw IllegalStateException(
            s"A save round trip changed [${divergence.subsystems.mkString(", ")}] at tick [${divergence.tick.value}]"
          )
        case None => loaded
      }
    }
}
