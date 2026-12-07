package io.github.sndnv.owe.game.testbed.town

import com.typesafe.config.ConfigFactory
import io.github.sndnv.owe.api.decay.Decay
import io.github.sndnv.owe.api.effect.AreaEffect
import io.github.sndnv.owe.api.placement.Condition
import io.github.sndnv.owe.api.placement.Placement
import io.github.sndnv.owe.api.placement.UndoSettings
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class TownFactorySpec extends AnyFlatSpec with Matchers {
  "The town's config" should "hold the default parameters" in {
    val parameters = TownFactorySpec.defaults

    parameters.undo shouldBe UndoSettings(window = 5L, depth = 4)
    parameters.visitDecay shouldBe Decay.Periodic(cadence = 40L, offset = 0L)
    parameters.roadPartial shouldBe Placement.Partial.Skip
    parameters.shrineDemolition shouldBe Placement.Demolition.Cascade
    parameters.homeConditions shouldBe Condition.AllOf(
      Vector(Condition.Near(types = Vector("testbed-town.road"), distance = 2, label = "road-access"))
    )
    parameters.farmConditions shouldBe Condition.AllOf(
      Vector(Condition.Flat(), Condition.Near(types = Vector("testbed-town.road"), distance = 1, label = "road-access"))
    )
    parameters.marketEffects shouldBe Vector(AreaEffect.Contribution("testbed-town.appeal", Vector(-2, 3)))
    (parameters.appealRange, parameters.growThreshold, parameters.harvestInterval) shouldBe (3, 3, 70L)
  }

  it should "reject numbers that are not integers" in {
    val defaults = ConfigFactory.parseResources("testbed-town.conf").getConfig("testbed-town.parameters")

    an[IllegalArgumentException] should be thrownBy TownParameters(
      ConfigFactory.parseString("grow-threshold = \"3.7\"").withFallback(defaults)
    )
    an[IllegalArgumentException] should be thrownBy TownParameters(
      ConfigFactory.parseString("home-interval = 2.5").withFallback(defaults)
    )
  }

  "The town factory" should "build the town from its config" in {
    val config = ConfigFactory.parseResources("testbed-town.conf").getConfig("testbed-town")

    val module = TownFactory.create(config)

    TownFactory.id shouldBe TownModule.Id
    module.id shouldBe TownModule.Id
    module.undoSettings shouldBe UndoSettings(window = 5L, depth = 4)
    module.entityTypes.map(_.name) shouldBe Seq(
      "testbed-town.road",
      "testbed-town.home",
      "testbed-town.farm",
      "testbed-town.market",
      "testbed-town.shrine",
      "testbed-town.statue",
      "testbed-town.walker",
      "testbed-town.ledger"
    )
  }
}

object TownFactorySpec {
  val defaults: TownParameters =
    TownParameters(ConfigFactory.parseResources("testbed-town.conf").getConfig("testbed-town.parameters"))
}
