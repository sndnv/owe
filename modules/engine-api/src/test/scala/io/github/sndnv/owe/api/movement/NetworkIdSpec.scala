package io.github.sndnv.owe.api.movement

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class NetworkIdSpec extends AnyFlatSpec with Matchers {
  "A NetworkId" should "be created from non-negative values" in {
    NetworkId(0).value shouldBe 0
    NetworkId(3).value shouldBe 3
  }

  it should "reject negative values" in {
    an[IllegalArgumentException] should be thrownBy NetworkId(-1)
  }

  it should "use zero for no network" in {
    NetworkId.Empty shouldBe NetworkId(0)
    NetworkId.Empty.isEmpty shouldBe true
    NetworkId(1).isEmpty shouldBe false
  }

  it should "be ordered by value" in {
    List(NetworkId(2), NetworkId(0), NetworkId(1)).sorted shouldBe List(NetworkId(0), NetworkId(1), NetworkId(2))
  }
}
