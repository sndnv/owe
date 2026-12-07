package io.github.sndnv.owe.api.core

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class FactionIdSpec extends AnyFlatSpec with Matchers {
  "A FactionId" should "be created from non-negative values" in {
    FactionId(0).value shouldBe 0
    FactionId(3).value shouldBe 3
  }

  it should "reject negative values" in {
    an[IllegalArgumentException] should be thrownBy FactionId(-1)
  }

  it should "use zero for no faction" in {
    FactionId.Empty shouldBe FactionId(0)
    FactionId.Empty.isEmpty shouldBe true
    FactionId(1).isEmpty shouldBe false
  }

  it should "be ordered by value" in {
    List(FactionId(2), FactionId(0), FactionId(1)).sorted shouldBe List(FactionId(0), FactionId(1), FactionId(2))
  }
}
