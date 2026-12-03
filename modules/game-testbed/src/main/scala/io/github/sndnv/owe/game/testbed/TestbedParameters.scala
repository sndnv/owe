package io.github.sndnv.owe.game.testbed

import io.github.sndnv.owe.api.core.Fixed
import io.github.sndnv.owe.api.decay.Decay

final case class TestbedParameters(
  homesPerCluster: Int = 15,
  farmsPerCluster: Int = 4,
  dayLength: Long = 50L,
  fieldInterval: Long = 5L,
  fieldRate: Fixed = Fixed.ratio(1, 4),
  harvestAmount: Int = 10,
  carrierLoad: Int = 20,
  carrierTravel: Int = 6,
  carrierStep: Long = 2L,
  marketInterval: Long = 10L,
  peddlerCost: Long = 15L,
  minPeddlerBudget: Int = 5,
  peddlerBudgetRange: Int = 10,
  peddlerStep: Long = 2L,
  homeCapacity: Int = 8,
  homeInterval: Long = 20L,
  maxAccess: Int = 3,
  accessDecay: Decay = Decay.Periodic(cadence = 50L, offset = 3L),
  pricingCadence: Long = 5L,
  priceBase: Int = 100,
  priceCap: Long = 1000L,
  censusCadence: Long = 50L,
  censusOffset: Long = 7L,
  maxTaxPercent: Int = 50,
  maxClusters: Int = 100000,
  milestoneStep: Int = 100
)
