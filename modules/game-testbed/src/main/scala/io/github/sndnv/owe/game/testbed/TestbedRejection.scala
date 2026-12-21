package io.github.sndnv.owe.game.testbed

import io.github.sndnv.owe.api.input.Rejection
import io.github.sndnv.owe.api.text.TextRef

enum TestbedRejection extends Rejection {
  case Malformed, TaxTooHigh, TooManyClusters, NotAFarm

  override def text: TextRef =
    this match {
      case Malformed       => TextRef(key = "testbed.rejection.malformed")
      case TaxTooHigh      => TextRef(key = "testbed.rejection.tax-too-high")
      case TooManyClusters => TextRef(key = "testbed.rejection.too-many-clusters")
      case NotAFarm        => TextRef(key = "testbed.rejection.not-a-farm")
    }
}
