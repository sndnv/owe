package io.github.sndnv.owe.game.testbed.town

import io.github.sndnv.owe.api.entity.EntityId
import io.github.sndnv.owe.api.event.Event

object TownEvents {
  final case class Returned(walker: EntityId) extends Event

  final case class Celebrated(home: EntityId) extends Event
}
