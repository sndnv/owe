package io.github.sndnv.owe.game.testbed

import com.typesafe.config.ConfigException
import com.typesafe.config.ConfigFactory
import io.github.sndnv.owe.api.config.ConfigNumbers
import io.github.sndnv.owe.api.core.Fixed
import io.github.sndnv.owe.api.core.SpaceId
import io.github.sndnv.owe.api.decay.Decay
import io.github.sndnv.owe.simulation.Simulation
import io.github.sndnv.owe.simulation.SimulationSettings
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class TestbedFactorySpec extends AnyFlatSpec with Matchers {
  "The testbed's config" should "hold the default clusters and parameters" in {
    val config = ConfigFactory.parseResources("testbed.conf").getConfig("testbed")

    ConfigNumbers.int(config, "clusters") shouldBe 2
    TestbedParameters(config.getConfig("parameters")) shouldBe TestbedParameters()
  }

  "TestbedParameters" should "be read from config" in {
    val config = ConfigFactory.parseString(
      """homes-per-cluster = 16
        |farms-per-cluster = 5
        |day-length = 51
        |field-interval = 6
        |field-rate = 0.5
        |harvest-amount = 11
        |carrier-load = 21
        |carrier-travel = 7
        |carrier-step = 3
        |market-interval = 12
        |peddler-cost = 17
        |min-peddler-budget = 8
        |peddler-budget-range = 13
        |peddler-step = 4
        |home-capacity = 9
        |home-interval = 22
        |max-access = 14
        |access-decay { type = never }
        |pricing-cadence = 18
        |price-base = 101
        |price-cap = 1001
        |census-cadence = 52
        |census-offset = 19
        |max-tax-percent = 53
        |max-clusters = 100001
        |milestone-step = 102
        |""".stripMargin
    )

    TestbedParameters(config) shouldBe TestbedParameters(
      homesPerCluster = 16,
      farmsPerCluster = 5,
      dayLength = 51L,
      fieldInterval = 6L,
      fieldRate = Fixed.ratio(1, 2),
      harvestAmount = 11,
      carrierLoad = 21,
      carrierTravel = 7,
      carrierStep = 3L,
      marketInterval = 12L,
      peddlerCost = 17L,
      minPeddlerBudget = 8,
      peddlerBudgetRange = 13,
      peddlerStep = 4L,
      homeCapacity = 9,
      homeInterval = 22L,
      maxAccess = 14,
      accessDecay = Decay.Never,
      pricingCadence = 18L,
      priceBase = 101,
      priceCap = 1001L,
      censusCadence = 52L,
      censusOffset = 19L,
      maxTaxPercent = 53,
      maxClusters = 100001,
      milestoneStep = 102
    )
  }

  they should "reject incomplete config" in {
    a[ConfigException.Missing] should be thrownBy TestbedParameters(ConfigFactory.parseString("homes-per-cluster = 3"))
  }

  they should "reject numbers that are not integers" in {
    val defaults = ConfigFactory.parseResources("testbed.conf").getConfig("testbed.parameters")

    an[IllegalArgumentException] should be thrownBy TestbedParameters(
      ConfigFactory.parseString("homes-per-cluster = 2.5").withFallback(defaults)
    )
    an[IllegalArgumentException] should be thrownBy TestbedParameters(
      ConfigFactory.parseString("day-length = 1e3").withFallback(defaults)
    )
  }

  "The TestbedFactory" should "create testbed modules from config" in {
    val config = ConfigFactory
      .parseString("clusters = 3, parameters.homes-per-cluster = 2")
      .withFallback(ConfigFactory.parseResources("testbed.conf").getConfig("testbed"))

    val module = TestbedFactory.create(config)
    val simulation = Simulation.create(
      module = module,
      seed = 1L,
      spaces = Seq(SpaceId(0)),
      settings = SimulationSettings(partitions = 1, wheelSize = 8, initialCapacity = 16)
    )

    module.id shouldBe TestbedFactory.id
    module match {
      case testbed: TestbedModule =>
        simulation.inspect(SpaceId(0))(view => (view.count(testbed.types.Farm), view.count(testbed.types.Home))) shouldBe (12, 6)
      case other => fail(s"Unexpected module [$other]")
    }
  }

  it should "reject cluster counts that are not integers" in {
    val config = ConfigFactory
      .parseString("clusters = 1.5")
      .withFallback(ConfigFactory.parseResources("testbed.conf").getConfig("testbed"))

    an[IllegalArgumentException] should be thrownBy TestbedFactory.create(config)
  }
}
