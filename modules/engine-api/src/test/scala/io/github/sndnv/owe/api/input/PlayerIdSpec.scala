package io.github.sndnv.owe.api.input

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class PlayerIdSpec extends AnyFlatSpec with Matchers {
  "A PlayerId" should "be created from non-negative values" in {
    PlayerId(0).value shouldBe 0
    PlayerId(3).value shouldBe 3
  }

  it should "reject negative values" in {
    an[IllegalArgumentException] should be thrownBy PlayerId(-1)
  }

  it should "be ordered by value" in {
    List(PlayerId(2), PlayerId(0), PlayerId(1)).sorted shouldBe List(PlayerId(0), PlayerId(1), PlayerId(2))
  }
}
