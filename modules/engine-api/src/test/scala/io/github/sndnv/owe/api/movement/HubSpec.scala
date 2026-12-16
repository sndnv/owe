package io.github.sndnv.owe.api.movement

import io.github.sndnv.owe.api.entity.EntityId
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class HubSpec extends AnyFlatSpec with Matchers {
  "A Hub" should "name an entity, a layer, a profile and a direction" in {
    val hub = Hub(entity = EntityId.fromValue(4L), layer = "test.road", profile = "test.cart", direction = Hub.Direction.From)

    hub.entity shouldBe EntityId.fromValue(4L)
    hub.layer shouldBe "test.road"
    hub.profile shouldBe "test.cart"
    hub.direction shouldBe Hub.Direction.From
    Hub.Direction.values.toVector shouldBe Vector(Hub.Direction.To, Hub.Direction.From)
  }

  it should "reject empty entities, layers and profiles" in {
    an[IllegalArgumentException] should be thrownBy Hub(
      entity = EntityId.Empty,
      layer = "test.road",
      profile = "test.cart",
      direction = Hub.Direction.To
    )
    an[IllegalArgumentException] should be thrownBy Hub(
      entity = EntityId.fromValue(4L),
      layer = "",
      profile = "test.cart",
      direction = Hub.Direction.To
    )
    an[IllegalArgumentException] should be thrownBy Hub(
      entity = EntityId.fromValue(4L),
      layer = "test.road",
      profile = "",
      direction = Hub.Direction.To
    )
  }
}
