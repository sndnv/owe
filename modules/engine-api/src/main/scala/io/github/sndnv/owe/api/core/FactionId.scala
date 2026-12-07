package io.github.sndnv.owe.api.core

opaque type FactionId = Int

object FactionId {
  val Empty: FactionId = 0

  def apply(value: Int): FactionId = {
    require(value >= 0, s"Faction ID must not be negative but [$value] provided")
    value
  }

  extension (id: FactionId) {
    def value: Int = id
    def isEmpty: Boolean = id == Empty
  }

  given Ordering[FactionId] = Ordering.Int
}
