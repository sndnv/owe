package io.github.sndnv.owe.game.testbed

import io.github.sndnv.owe.api.random.RandomPurpose

object TestbedPurposes {
  val FieldYield: RandomPurpose = RandomPurpose("testbed.field-yield")
  val PeddlerRoute: RandomPurpose = RandomPurpose("testbed.peddler-route")
  val CensusAudit: RandomPurpose = RandomPurpose("testbed.census-audit")
  val All: Seq[RandomPurpose] = Seq(FieldYield, PeddlerRoute, CensusAudit)
}
