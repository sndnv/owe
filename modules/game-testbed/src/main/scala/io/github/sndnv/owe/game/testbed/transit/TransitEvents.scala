package io.github.sndnv.owe.game.testbed.transit

import io.github.sndnv.owe.api.event.Event

object TransitEvents {
  enum Count(val column: String) {
    case Bought extends Count("bought")
    case Returned extends Count("returned")
    case Delivered extends Count("delivered")
    case Served extends Count("served")
    case Gathered extends Count("gathered")
    case Patrolled extends Count("patrolled")
    case Retreated extends Count("retreated")
    case Stranded extends Count("stranded")
  }

  final case class Counted(count: Count) extends Event
}
