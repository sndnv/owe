package io.github.sndnv.owe.game.testbed

import com.typesafe.config.Config
import io.github.sndnv.owe.api.config.ConfigNumbers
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

object TestbedParameters {
  def apply(config: Config): TestbedParameters =
    TestbedParameters(
      homesPerCluster = ConfigNumbers.int(config, "homes-per-cluster"),
      farmsPerCluster = ConfigNumbers.int(config, "farms-per-cluster"),
      dayLength = ConfigNumbers.long(config, "day-length"),
      fieldInterval = ConfigNumbers.long(config, "field-interval"),
      fieldRate = Fixed.parse(config.getString("field-rate")),
      harvestAmount = ConfigNumbers.int(config, "harvest-amount"),
      carrierLoad = ConfigNumbers.int(config, "carrier-load"),
      carrierTravel = ConfigNumbers.int(config, "carrier-travel"),
      carrierStep = ConfigNumbers.long(config, "carrier-step"),
      marketInterval = ConfigNumbers.long(config, "market-interval"),
      peddlerCost = ConfigNumbers.long(config, "peddler-cost"),
      minPeddlerBudget = ConfigNumbers.int(config, "min-peddler-budget"),
      peddlerBudgetRange = ConfigNumbers.int(config, "peddler-budget-range"),
      peddlerStep = ConfigNumbers.long(config, "peddler-step"),
      homeCapacity = ConfigNumbers.int(config, "home-capacity"),
      homeInterval = ConfigNumbers.long(config, "home-interval"),
      maxAccess = ConfigNumbers.int(config, "max-access"),
      accessDecay = Decay(config.getConfig("access-decay")),
      pricingCadence = ConfigNumbers.long(config, "pricing-cadence"),
      priceBase = ConfigNumbers.int(config, "price-base"),
      priceCap = ConfigNumbers.long(config, "price-cap"),
      censusCadence = ConfigNumbers.long(config, "census-cadence"),
      censusOffset = ConfigNumbers.long(config, "census-offset"),
      maxTaxPercent = ConfigNumbers.int(config, "max-tax-percent"),
      maxClusters = ConfigNumbers.int(config, "max-clusters"),
      milestoneStep = ConfigNumbers.int(config, "milestone-step")
    )
}
