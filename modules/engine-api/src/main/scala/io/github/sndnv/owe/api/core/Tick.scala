package io.github.sndnv.owe.api.core

opaque type Tick = Long

object Tick {
  def apply(value: Long): Tick = {
    require(value >= 0L, s"Tick must not be negative but [$value] provided")
    value
  }

  extension (tick: Tick) def value: Long = tick

  given Ordering[Tick] = Ordering.Long
}
