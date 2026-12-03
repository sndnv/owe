package io.github.sndnv.owe.bench

import io.github.sndnv.owe.api.core.Fixed
import io.github.sndnv.owe.game.testbed.TestbedModule
import io.github.sndnv.owe.game.testbed.TestbedParameters

object BenchmarkScale {
  val ClustersPerScale: Int = 100

  val Parameters: TestbedParameters = TestbedParameters(
    fieldRate = Fixed.ratio(1, 2),
    carrierLoad = 10,
    carrierTravel = 10,
    marketInterval = 2L,
    peddlerCost = 8L,
    minPeddlerBudget = 5,
    peddlerBudgetRange = 10
  )

  def module(scale: Int): TestbedModule = TestbedModule(ClustersPerScale * scale, Parameters)
}
