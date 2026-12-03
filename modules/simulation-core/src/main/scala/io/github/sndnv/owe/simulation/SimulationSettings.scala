package io.github.sndnv.owe.simulation

import io.github.sndnv.owe.simulation.log.LogSink

final case class SimulationSettings(
  partitions: Int,
  wheelSize: Int,
  initialCapacity: Int,
  logSink: LogSink = LogSink.Silent
)
