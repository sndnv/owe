package io.github.sndnv.owe.api.core

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class SpaceIdSpec extends AnyFlatSpec with Matchers {
  "A SpaceId" should "be created from non-negative values" in {
    SpaceId(0).value shouldBe 0
    SpaceId(7).value shouldBe 7
  }

  it should "reject negative values" in {
    an[IllegalArgumentException] should be thrownBy SpaceId(-1)
  }

  it should "be ordered by value" in {
    List(SpaceId(2), SpaceId(0), SpaceId(1)).sorted shouldBe List(SpaceId(0), SpaceId(1), SpaceId(2))
  }
}
