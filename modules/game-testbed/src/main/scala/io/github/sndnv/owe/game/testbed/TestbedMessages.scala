package io.github.sndnv.owe.game.testbed

import io.github.sndnv.owe.api.entity.Message

object TestbedMessages {
  final case class Harvest(amount: Int) extends Message

  final case class Deliver(load: Int) extends Message

  case object Visit extends Message
}
