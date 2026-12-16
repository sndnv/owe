package io.github.sndnv.owe.api.movement

import com.typesafe.config.ConfigException
import com.typesafe.config.ConfigFactory
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class MovementSpec extends AnyFlatSpec with Matchers {
  "A Movement" should "require a cost profile and a positive speed" in {
    Movement(profile = "test.walker", speed = 1) shouldBe Movement(profile = "test.walker", speed = 1)
    an[IllegalArgumentException] should be thrownBy Movement(profile = "", speed = 1)
    an[IllegalArgumentException] should be thrownBy Movement(profile = "test.walker", speed = 0)
  }

  it should "be read from config" in {
    Movement(ConfigFactory.parseString("profile = test.cart, speed = 97")) shouldBe Movement(profile = "test.cart", speed = 97)
    Movement(ConfigFactory.parseString("profile = test.crier, speed = 64, step-wakes = true")) shouldBe Movement(
      profile = "test.crier",
      speed = 64,
      stepWakes = true
    )
    Movement(ConfigFactory.parseString("profile = test.crier, speed = 64, step-wakes = false")).stepWakes shouldBe false
    a[ConfigException.WrongType] should be thrownBy Movement(
      ConfigFactory.parseString("profile = test.crier, speed = 64, step-wakes = 3")
    )
    Movement(ConfigFactory.parseString("profile = test.cart, speed = 97")).occupancy shouldBe None
    Movement(ConfigFactory.parseString("profile = test.porter, speed = 64, occupancy { blocked-limit = 3 }")) shouldBe Movement(
      profile = "test.porter",
      speed = 64,
      occupancy = Some(Movement.Occupancy(blockedLimit = 3))
    )
    a[ConfigException.Missing] should be thrownBy Movement(
      ConfigFactory.parseString("profile = test.porter, speed = 64, occupancy {}")
    )
    a[ConfigException.WrongType] should be thrownBy Movement(
      ConfigFactory.parseString("profile = test.porter, speed = 64, occupancy = 3")
    )
    an[IllegalArgumentException] should be thrownBy Movement(
      ConfigFactory.parseString("profile = test.porter, speed = 64, occupancy { blocked-limit = 0 }")
    )
    a[ConfigException.Missing] should be thrownBy Movement(ConfigFactory.parseString("speed = 1"))
    a[ConfigException.Missing] should be thrownBy Movement(ConfigFactory.parseString("profile = test.cart"))
    an[IllegalArgumentException] should be thrownBy Movement(ConfigFactory.parseString("profile = \"\", speed = 1"))
    an[IllegalArgumentException] should be thrownBy Movement(ConfigFactory.parseString("profile = test.cart, speed = -2"))
  }

  it should "require a positive blocked limit for occupancy" in {
    Movement.Occupancy(blockedLimit = 1) shouldBe Movement.Occupancy(blockedLimit = 1)
    an[IllegalArgumentException] should be thrownBy Movement.Occupancy(blockedLimit = 0)
    an[IllegalArgumentException] should be thrownBy Movement.Occupancy(blockedLimit = -4)
  }

  it should "measure steps in 1/256 of a tile" in {
    (Movement.Straight, Movement.Diagonal) shouldBe (256, 362)
  }
}
