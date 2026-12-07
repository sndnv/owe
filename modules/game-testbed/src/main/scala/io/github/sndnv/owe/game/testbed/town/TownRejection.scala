package io.github.sndnv.owe.game.testbed.town

import io.github.sndnv.owe.api.input.Rejection

enum TownRejection extends Rejection {
  case Malformed, NotAHome
}
