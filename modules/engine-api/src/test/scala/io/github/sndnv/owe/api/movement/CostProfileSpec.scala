package io.github.sndnv.owe.api.movement

import com.typesafe.config.ConfigException
import com.typesafe.config.ConfigFactory
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class CostProfileSpec extends AnyFlatSpec with Matchers {
  private val road = CostProfile.Layer(layer = "test.road", weights = Vector(CostProfile.Weight("road", 1)))

  "A CostProfile" should "allow no height steps and no transitions by default" in {
    val profile = CostProfile(name = "test.walker", layers = Vector(road))

    profile.maxStep shouldBe 0
    profile.transitions shouldBe Vector.empty
    road.ramps shouldBe Vector.empty
  }

  it should "reject empty names, invalid layers, negative steps and repeated transitions" in {
    val land = CostProfile.Layer(layer = "test.land", weights = Vector(CostProfile.Weight("grass", 2)))

    noException should be thrownBy CostProfile(
      name = "test.walker",
      layers = Vector(road, land),
      transitions = Vector("test.stairs", "test.dock")
    )
    an[IllegalArgumentException] should be thrownBy CostProfile(name = "", layers = Vector(road))
    an[IllegalArgumentException] should be thrownBy CostProfile(name = "test.walker", layers = Vector.empty)
    an[IllegalArgumentException] should be thrownBy CostProfile(name = "test.walker", layers = Vector(road, road))
    an[IllegalArgumentException] should be thrownBy CostProfile(name = "test.walker", layers = Vector(road), maxStep = -1)
    an[IllegalArgumentException] should be thrownBy CostProfile(
      name = "test.walker",
      layers = Vector(road),
      transitions = Vector("test.stairs", "test.stairs")
    )
  }

  "A cost profile layer" should "reject missing or repeated weights and repeated ramps" in {
    an[IllegalArgumentException] should be thrownBy CostProfile.Layer(layer = "test.road", weights = Vector.empty)
    an[IllegalArgumentException] should be thrownBy CostProfile.Layer(
      layer = "test.road",
      weights = Vector(CostProfile.Weight("road", 1), CostProfile.Weight("road", 2))
    )
    an[IllegalArgumentException] should be thrownBy CostProfile.Layer(
      layer = "test.road",
      weights = Vector(CostProfile.Weight("road", 1)),
      ramps = Vector("ramp", "ramp")
    )
  }

  "A cost profile weight" should "be in range" in {
    noException should be thrownBy CostProfile.Weight("road", 1)
    noException should be thrownBy CostProfile.Weight("road", CostProfile.MaxWeight)
    an[IllegalArgumentException] should be thrownBy CostProfile.Weight("road", 0)
    an[IllegalArgumentException] should be thrownBy CostProfile.Weight("road", CostProfile.MaxWeight + 1)
  }

  "A CostProfile" should "be read from config" in {
    CostProfile(
      ConfigFactory.parseString(
        """name = test.walker
          |max-step = 1
          |transitions = [test.stairs]
          |layers = [
          |  { layer = test.road, weights = [{ class = road, weight = 1 }, { class = garden, weight = 3 }], ramps = [ramp] },
          |  { layer = test.land, weights = [{ class = grass, weight = 2 }] }
          |]""".stripMargin
      )
    ) shouldBe CostProfile(
      name = "test.walker",
      layers = Vector(
        CostProfile.Layer(
          layer = "test.road",
          weights = Vector(CostProfile.Weight("road", 1), CostProfile.Weight("garden", 3)),
          ramps = Vector("ramp")
        ),
        CostProfile.Layer(layer = "test.land", weights = Vector(CostProfile.Weight("grass", 2)))
      ),
      maxStep = 1,
      transitions = Vector("test.stairs")
    )
    CostProfile(
      ConfigFactory.parseString("name = test.walker, layers = [{ layer = test.road, weights = [{ class = road, weight = 1 }] }]")
    ) shouldBe CostProfile(name = "test.walker", layers = Vector(road))
  }

  it should "require names, layers and integer weights" in {
    a[ConfigException.Missing] should be thrownBy CostProfile(ConfigFactory.parseString("name = test.walker"))
    a[ConfigException.Missing] should be thrownBy CostProfile(
      ConfigFactory.parseString("layers = [{ layer = test.road, weights = [{ class = road, weight = 1 }] }]")
    )
    a[ConfigException.Missing] should be thrownBy CostProfile(
      ConfigFactory.parseString("name = test.walker, layers = [{ weights = [{ class = road, weight = 1 }] }]")
    )
    a[ConfigException.Missing] should be thrownBy CostProfile(
      ConfigFactory.parseString("name = test.walker, layers = [{ layer = test.road, weights = [{ weight = 1 }] }]")
    )
    an[IllegalArgumentException] should be thrownBy CostProfile(
      ConfigFactory.parseString(
        "name = test.walker, layers = [{ layer = test.road, weights = [{ class = road, weight = 1.5 }] }]"
      )
    )
    an[IllegalArgumentException] should be thrownBy CostProfile(
      ConfigFactory.parseString(
        "name = test.walker, max-step = 0.5, layers = [{ layer = test.road, weights = [{ class = road, weight = 1 }] }]"
      )
    )
  }

  they should "be read as lists" in {
    CostProfile.all(
      config = ConfigFactory.parseString(
        """profiles = [
          |  { name = test.walker, layers = [{ layer = test.road, weights = [{ class = road, weight = 1 }] }] },
          |  { name = test.cart, layers = [{ layer = test.road, weights = [{ class = road, weight = 1 }] }] }
          |]""".stripMargin
      ),
      path = "profiles"
    ) shouldBe Vector(
      CostProfile(name = "test.walker", layers = Vector(road)),
      CostProfile(name = "test.cart", layers = Vector(road))
    )
  }
}
