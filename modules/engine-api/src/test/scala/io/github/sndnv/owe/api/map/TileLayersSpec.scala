package io.github.sndnv.owe.api.map

import io.github.sndnv.owe.api.entity.EntityId
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class TileLayersSpec extends AnyFlatSpec with Matchers {
  import TileLayersSpec.TestLayers

  "TileLayers" should "list their layers in declaration order" in {
    TestLayers.layers.map(_.name) shouldBe List(
      "test.count",
      "test.rate",
      "test.total",
      "test.since",
      "test.owner",
      "test.open",
      "test.level"
    )
  }

  they should "assign layer positions per storage kind, in declaration order" in {
    TestLayers.count.position shouldBe 0
    TestLayers.rate.position shouldBe 1
    TestLayers.level.position shouldBe 2
    TestLayers.total.position shouldBe 0
    TestLayers.since.position shouldBe 1
    TestLayers.owner.position shouldBe 2
    TestLayers.open.position shouldBe 0
  }

  they should "provide defaults for long-backed layers" in {
    TestLayers.total.default shouldBe 0L
    TestLayers.since.default shouldBe 0L
    TestLayers.owner.default shouldBe EntityId.Empty.value
  }
}

object TileLayersSpec {
  object TestLayers extends TileLayers {
    val count: TileLayer.OfInt = intLayer("test.count")
    val rate: TileLayer.OfFixed = fixedLayer("test.rate")
    val total: TileLayer.OfLong = longLayer("test.total")
    val since: TileLayer.OfTick = tickLayer("test.since")
    val owner: TileLayer.OfEntityId = entityLayer("test.owner")
    val open: TileLayer.OfBoolean = booleanLayer("test.open")
    val level: TileLayer.OfInt = intLayer("test.level")
  }
}
