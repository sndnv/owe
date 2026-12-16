package io.github.sndnv.owe.api.movement

import io.github.sndnv.owe.api.map.TileLayer
import io.github.sndnv.owe.api.map.TileLayers
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class MovementLayerSpec extends AnyFlatSpec with Matchers {
  import MovementLayerSpec.Ground

  "A MovementLayer" should "number its classes from one" in {
    val layer = MovementLayer(name = "test.land", kind = MovementLayer.Kind.Grid, classes = Vector("grass", "sand", "rock"))

    layer.terrain shouldBe None
    layer.classValue("grass") shouldBe 1
    layer.classValue("rock") shouldBe 3
    an[IllegalArgumentException] should be thrownBy layer.classValue("water")
  }

  it should "take classes from terrain only on grid layers" in {
    noException should be thrownBy MovementLayer(
      name = "test.land",
      kind = MovementLayer.Kind.Grid,
      classes = Vector("grass"),
      terrain = Some(Ground.terrain)
    )
    an[IllegalArgumentException] should be thrownBy MovementLayer(
      name = "test.road",
      kind = MovementLayer.Kind.Network,
      classes = Vector("road"),
      terrain = Some(Ground.terrain)
    )
  }

  it should "reject empty names and invalid classes" in {
    val classes = (1 to MovementLayer.MaxClasses).toVector.map(index => s"class-$index")

    noException should be thrownBy MovementLayer(name = "test.road", kind = MovementLayer.Kind.Network, classes = classes)
    an[IllegalArgumentException] should be thrownBy MovementLayer(name = "", kind = MovementLayer.Kind.Network, classes = classes)
    an[IllegalArgumentException] should be thrownBy MovementLayer(
      name = "test.road",
      kind = MovementLayer.Kind.Network,
      classes = classes :+ "extra"
    )
    an[IllegalArgumentException] should be thrownBy MovementLayer(
      name = "test.road",
      kind = MovementLayer.Kind.Network,
      classes = Vector.empty
    )
    an[IllegalArgumentException] should be thrownBy MovementLayer(
      name = "test.road",
      kind = MovementLayer.Kind.Network,
      classes = Vector("road", "")
    )
    an[IllegalArgumentException] should be thrownBy MovementLayer(
      name = "test.road",
      kind = MovementLayer.Kind.Network,
      classes = Vector("road", "gate", "road")
    )
  }
}

object MovementLayerSpec {
  object Ground extends TileLayers {
    val terrain: TileLayer.OfInt = intLayer("test.terrain")
  }
}
