package io.github.sndnv.owe.api.input

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class RoutingSpec extends AnyFlatSpec with Matchers {
  "A Routing" should "keep the order that replays store" in {
    Routing.values.toSeq shouldBe Seq(Routing.Straight, Routing.LShape)
  }

  it should "be created from valid values" in {
    Routing.fromValue(0) shouldBe Routing.Straight
    Routing.fromValue(1) shouldBe Routing.LShape
  }

  it should "reject invalid values" in {
    the[IllegalArgumentException] thrownBy Routing.fromValue(2) should have message
      "requirement failed: Routing must be in [0, 2) but [2] provided"
    an[IllegalArgumentException] should be thrownBy Routing.fromValue(-1)
  }
}
