package io.github.sndnv.owe.api.decay

import io.github.sndnv.owe.api.core.Tick

sealed trait Decay {
  final def boundaries(from: Tick, until: Tick): Long = {
    require(from.value <= until.value, s"Decay interval end [${until.value}] is before its start [${from.value}]")
    this match {
      case Decay.Never                     => 0L
      case Decay.Periodic(cadence, offset) =>
        Math.floorDiv(until.value - 1L - offset, cadence) - Math.floorDiv(from.value - 1L - offset, cadence)
    }
  }
}

object Decay {
  case object Never extends Decay

  final case class Periodic(cadence: Long, offset: Long) extends Decay {
    require(cadence > 0L, s"Decay cadence must be positive but [$cadence] provided")
    require(offset >= 0L && offset < cadence, s"Decay offset must be in [0, $cadence) but [$offset] provided")
  }
}
