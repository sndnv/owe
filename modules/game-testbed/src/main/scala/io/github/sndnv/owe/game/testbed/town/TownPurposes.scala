package io.github.sndnv.owe.game.testbed.town

import io.github.sndnv.owe.api.random.RandomPurpose

object TownPurposes {
  val Wander: RandomPurpose = RandomPurpose("testbed-town.wander")
  val All: Seq[RandomPurpose] = Seq(Wander)
}
