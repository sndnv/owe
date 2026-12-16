package io.github.sndnv.owe.api.movement

opaque type NetworkId = Int

object NetworkId {
  val Empty: NetworkId = 0

  def apply(value: Int): NetworkId = {
    require(value >= 0, s"Network ID must not be negative but [$value] provided")
    value
  }

  extension (id: NetworkId) {
    def value: Int = id
    def isEmpty: Boolean = id == Empty
  }

  given Ordering[NetworkId] = Ordering.Int
}
