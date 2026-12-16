package io.github.sndnv.owe.api.movement

import com.typesafe.config.ConfigException
import com.typesafe.config.ConfigFactory
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class TransitionSpec extends AnyFlatSpec with Matchers {
  "A Transition" should "connect two different layers at a cost in range" in {
    noException should be thrownBy Transition(name = "test.stairs", from = "test.land", to = "test.wall", cost = 0)
    noException should be thrownBy Transition(
      name = "test.stairs",
      from = "test.land",
      to = "test.wall",
      cost = Transition.MaxCost
    )
    an[IllegalArgumentException] should be thrownBy Transition(name = "", from = "test.land", to = "test.wall", cost = 1)
    an[IllegalArgumentException] should be thrownBy Transition(
      name = "test.stairs",
      from = "test.land",
      to = "test.land",
      cost = 1
    )
    an[IllegalArgumentException] should be thrownBy Transition(
      name = "test.stairs",
      from = "test.land",
      to = "test.wall",
      cost = -1
    )
    an[IllegalArgumentException] should be thrownBy Transition(
      name = "test.stairs",
      from = "test.land",
      to = "test.wall",
      cost = Transition.MaxCost + 1
    )
  }

  it should "be read from config" in {
    Transition(ConfigFactory.parseString("name = test.dock, from = test.land, to = test.water, cost = 512")) shouldBe
      Transition(name = "test.dock", from = "test.land", to = "test.water", cost = 512)
    a[ConfigException.Missing] should be thrownBy Transition(ConfigFactory.parseString("name = test.dock, from = test.land"))
    an[IllegalArgumentException] should be thrownBy Transition(
      ConfigFactory.parseString("name = test.dock, from = test.land, to = test.water, cost = 1e3")
    )
  }

  they should "be read as lists" in {
    Transition.all(
      config = ConfigFactory.parseString(
        """transitions = [
          |  { name = test.dock, from = test.land, to = test.water, cost = 512 },
          |  { name = test.stairs, from = test.land, to = test.wall, cost = 256 }
          |]""".stripMargin
      ),
      path = "transitions"
    ) shouldBe Vector(
      Transition(name = "test.dock", from = "test.land", to = "test.water", cost = 512),
      Transition(name = "test.stairs", from = "test.land", to = "test.wall", cost = 256)
    )
  }
}
