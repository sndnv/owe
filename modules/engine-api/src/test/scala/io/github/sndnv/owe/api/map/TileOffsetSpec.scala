package io.github.sndnv.owe.api.map

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class TileOffsetSpec extends AnyFlatSpec with Matchers {
  "A TileOffset" should "support offsets in both directions" in {
    TileOffset(dx = -4095, dy = 4095) shouldBe TileOffset(dx = -4095, dy = 4095)
    TileOffset(dx = 4095, dy = -4095).dx shouldBe 4095
    TileOffset(dx = 4095, dy = -4095).dy shouldBe -4095
  }

  it should "reject offsets outside of the map limits" in {
    an[IllegalArgumentException] should be thrownBy TileOffset(dx = -4096, dy = 0)
    an[IllegalArgumentException] should be thrownBy TileOffset(dx = 4096, dy = 0)
    an[IllegalArgumentException] should be thrownBy TileOffset(dx = 0, dy = -4096)
    an[IllegalArgumentException] should be thrownBy TileOffset(dx = 0, dy = 4096)
  }
}
