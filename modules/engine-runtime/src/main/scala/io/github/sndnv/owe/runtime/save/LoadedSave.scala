package io.github.sndnv.owe.runtime.save

import io.github.sndnv.owe.protocol.save.SaveHeader
import io.github.sndnv.owe.simulation.Simulation

final case class LoadedSave(simulation: Simulation, header: SaveHeader, behaviorChanged: Boolean)
