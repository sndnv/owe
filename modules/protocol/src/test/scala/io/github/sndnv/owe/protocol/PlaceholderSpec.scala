package io.github.sndnv.owe.protocol

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import scalapb.json4s.JsonFormat

class PlaceholderSpec extends AnyFlatSpec with Matchers {
  "A Placeholder" should "support binary round-trips" in {
    Placeholder.parseFrom(message.toByteArray) should be(message)
  }

  it should "support JSON round-trips" in {
    JsonFormat.fromJsonString[Placeholder](JsonFormat.toJsonString(message)) should be(message)
  }

  it should "use the proto3 JSON mapping" in {
    JsonFormat.toJsonString(message) should be("""{"id":"42","label":"test"}""")
  }

  private val message = Placeholder(id = 42L, label = "test")
}
