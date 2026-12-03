package io.github.sndnv.owe.api.core

opaque type SpaceId = Int

object SpaceId {
  def apply(value: Int): SpaceId = {
    require(value >= 0, s"Space ID must not be negative but [$value] provided")
    value
  }

  extension (id: SpaceId) def value: Int = id

  given Ordering[SpaceId] = Ordering.Int
}
