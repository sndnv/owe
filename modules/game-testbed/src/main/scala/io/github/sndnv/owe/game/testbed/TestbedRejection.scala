package io.github.sndnv.owe.game.testbed

import io.github.sndnv.owe.api.input.Rejection

enum TestbedRejection extends Rejection {
  case Malformed, TaxTooHigh, TooManyClusters, NotAFarm
}
