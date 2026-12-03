package io.github.sndnv.owe.protocol.save

import com.google.protobuf.ByteString
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import scalapb.json4s.JsonFormat

class SaveHeaderSpec extends AnyFlatSpec with Matchers {
  "A SaveHeader" should "support binary round-trips" in {
    SaveHeader.parseFrom(header.toByteArray) shouldBe header
  }

  it should "support JSON round-trips" in {
    JsonFormat.fromJsonString[SaveHeader](JsonFormat.toJsonString(header)) shouldBe header
  }

  it should "use the proto3 JSON mapping" in {
    JsonFormat.toJsonString(header) shouldBe
      """{"engineSchema":1,"engineBehavior":2,"module":"testbed","moduleSchema":3,"moduleBehavior":4,"configHash":"AQID","episode":"first","seed":"42"}"""
  }

  private val header = SaveHeader(
    engineSchema = 1,
    engineBehavior = 2,
    module = "testbed",
    moduleSchema = 3,
    moduleBehavior = 4,
    configHash = ByteString.copyFrom(Array[Byte](1, 2, 3)),
    episode = "first",
    seed = 42L
  )
}
