package io.github.sndnv.owe.game.testbed.town

import io.github.sndnv.owe.api.input.Rejection
import io.github.sndnv.owe.api.text.TextRef

enum TownRejection extends Rejection {
  case Malformed, NotAHome

  override def text: TextRef =
    this match {
      case Malformed => TextRef(key = "testbed-town.rejection.malformed")
      case NotAHome  => TextRef(key = "testbed-town.rejection.not-a-home")
    }
}
