package io.github.sndnv.owe.api.input

enum Routing {
  case Straight, LShape, Pathfind
}

object Routing {
  def fromValue(value: Int): Routing = {
    require(value >= 0 && value < values.length, s"Routing must be in [0, ${values.length}) but [$value] provided")
    fromOrdinal(value)
  }
}
