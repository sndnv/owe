package io.github.sndnv.owe.api.entity

import io.github.sndnv.owe.api.core.Tick

opaque type WakeRequest = Long

object WakeRequest {
  val Never: WakeRequest = -1L
  val OnMessage: WakeRequest = -2L

  def at(tick: Tick): WakeRequest = tick.value

  def fromValue(value: Long): WakeRequest = {
    require(value >= OnMessage, s"Invalid wake request value [$value] provided")
    value
  }

  extension (request: WakeRequest) {
    def value: Long = request

    def isTimed: Boolean = request >= 0L

    def tick: Tick = {
      require(request >= 0L, s"Wake request [$request] is not timed")
      Tick(request)
    }
  }
}
