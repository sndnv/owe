package io.github.sndnv.owe.api.core

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class TickSpec extends AnyFlatSpec with Matchers {
  "A Tick" should "be created from non-negative values" in {
    Tick(0L).value shouldBe 0L
    Tick(42L).value shouldBe 42L
  }

  it should "reject negative values" in {
    an[IllegalArgumentException] should be thrownBy Tick(-1L)
  }

  it should "be ordered by value" in {
    List(Tick(3L), Tick(1L), Tick(2L)).sorted shouldBe List(Tick(1L), Tick(2L), Tick(3L))
  }
}
