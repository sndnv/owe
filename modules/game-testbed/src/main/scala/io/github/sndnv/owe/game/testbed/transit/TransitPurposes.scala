package io.github.sndnv.owe.game.testbed.transit

import io.github.sndnv.owe.api.random.RandomPurpose

object TransitPurposes {
  val Festival: RandomPurpose = RandomPurpose("testbed-transit.festival")
  val All: Seq[RandomPurpose] = Seq(Festival)
}
