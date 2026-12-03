package io.github.sndnv.owe.api.input

opaque type PlayerId = Int

object PlayerId {
  def apply(value: Int): PlayerId = {
    require(value >= 0, s"Player ID must not be negative but [$value] provided")
    value
  }

  extension (id: PlayerId) def value: Int = id

  given Ordering[PlayerId] = Ordering.Int
}
