package io.github.sndnv.owe.simulation.map

import io.github.sndnv.owe.api.map.TileLayer
import io.github.sndnv.owe.api.map.TileLayers
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class LayerRegistrySpec extends AnyFlatSpec with Matchers {
  import LayerRegistrySpec.Flags
  import LayerRegistrySpec.Repeated
  import LayerRegistrySpec.Reserved
  import LayerRegistrySpec.Unnamed

  "A LayerRegistry" should "group its layers by storage kind" in {
    val registry = LayerRegistry(TestLayers.layers)

    registry.layers shouldBe TestLayers.layers.toVector
    registry.ints shouldBe Vector(TestLayers.count, TestLayers.rate)
    registry.longs shouldBe Vector(TestLayers.total, TestLayers.since, TestLayers.owner)
    registry.booleans shouldBe Vector(TestLayers.open)
    LayerRegistry(Seq.empty).layers shouldBe empty
  }

  it should "reject invalid layer names" in {
    an[IllegalArgumentException] should be thrownBy LayerRegistry(Unnamed.layers)
    an[IllegalArgumentException] should be thrownBy LayerRegistry(Reserved.layers)
    an[IllegalArgumentException] should be thrownBy LayerRegistry(Repeated.layers)
  }

  it should "reject layers that are missing, reordered or declared by more than one object" in {
    an[IllegalArgumentException] should be thrownBy LayerRegistry(TestLayers.layers.drop(1))
    an[IllegalArgumentException] should be thrownBy LayerRegistry(TestLayers.layers.reverse)
    an[IllegalArgumentException] should be thrownBy LayerRegistry(Seq(TestLayers.count, TestLayers.rate, TestLayers.since))
    an[IllegalArgumentException] should be thrownBy LayerRegistry(Seq(Flags.second))
    an[IllegalArgumentException] should be thrownBy LayerRegistry(TestLayers.layers ++ Flags.layers)
  }
}

object LayerRegistrySpec {
  object Unnamed extends TileLayers {
    val value: TileLayer.OfInt = intLayer("")
  }

  object Reserved extends TileLayers {
    val value: TileLayer.OfInt = intLayer("owe.height")
  }

  object Repeated extends TileLayers {
    val first: TileLayer.OfInt = intLayer("same")
    val second: TileLayer.OfLong = longLayer("same")
  }

  object Flags extends TileLayers {
    val first: TileLayer.OfBoolean = booleanLayer("flags.first")
    val second: TileLayer.OfBoolean = booleanLayer("flags.second")
  }
}
