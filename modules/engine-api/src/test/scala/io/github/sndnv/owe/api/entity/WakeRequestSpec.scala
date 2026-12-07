package io.github.sndnv.owe.api.entity

import io.github.sndnv.owe.api.core.Tick
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class WakeRequestSpec extends AnyFlatSpec with Matchers {
  "A WakeRequest" should "support timed requests" in {
    val request = WakeRequest.at(Tick(42L))

    request.isTimed shouldBe true
    request.tick shouldBe Tick(42L)
    request.value shouldBe 42L
    WakeRequest.at(Tick(0L)).isTimed shouldBe true
    WakeRequest.at(Tick(0L)).tick shouldBe Tick(0L)
  }

  it should "support untimed requests" in {
    WakeRequest.Never.isTimed shouldBe false
    WakeRequest.OnMessage.isTimed shouldBe false
    WakeRequest.Never should not be WakeRequest.OnMessage
    an[IllegalArgumentException] should be thrownBy WakeRequest.Never.tick
  }

  it should "be created from valid values" in {
    WakeRequest.fromValue(WakeRequest.Never.value) shouldBe WakeRequest.Never
    WakeRequest.fromValue(WakeRequest.OnMessage.value) shouldBe WakeRequest.OnMessage
    WakeRequest.fromValue(7L) shouldBe WakeRequest.at(Tick(7L))
  }

  it should "reject invalid values" in {
    an[IllegalArgumentException] should be thrownBy WakeRequest.fromValue(-3L)
  }
}
