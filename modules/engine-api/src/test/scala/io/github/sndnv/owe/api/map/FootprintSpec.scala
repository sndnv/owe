package io.github.sndnv.owe.api.map

import io.github.sndnv.owe.api.map.Orientation.Mirrored0
import io.github.sndnv.owe.api.map.Orientation.Rotated90
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import scala.collection.immutable.BitSet

class FootprintSpec extends AnyFlatSpec with Matchers {
  private val shape = Footprint(width = 3, height = 2, tiles = BitSet(0, 1, 2, 3))

  private def offsetsOf(footprint: Footprint): Set[TileOffset] =
    (for {
      y <- 0 until footprint.height
      x <- 0 until footprint.width
      if footprint.contains(TileOffset(dx = x, dy = y))
    } yield TileOffset(dx = x, dy = y)).toSet

  "A Footprint" should "be created as a rectangle" in {
    Footprint.rectangle(width = 3, height = 2) shouldBe Footprint(width = 3, height = 2, tiles = BitSet(0, 1, 2, 3, 4, 5))
    Footprint.rectangle(width = 1, height = 1) shouldBe Footprint(width = 1, height = 1, tiles = BitSet(0))
    Footprint.rectangle(width = 4096, height = 1).tiles.size shouldBe 4096
    Footprint.rectangle(width = 1, height = 4096).tiles.size shouldBe 4096
  }

  it should "reject invalid bounds" in {
    an[IllegalArgumentException] should be thrownBy Footprint(width = 0, height = 1, tiles = BitSet(0))
    an[IllegalArgumentException] should be thrownBy Footprint(width = 1, height = 0, tiles = BitSet(0))
    an[IllegalArgumentException] should be thrownBy Footprint(width = 4097, height = 1, tiles = BitSet(0, 4096))
    an[IllegalArgumentException] should be thrownBy Footprint(width = 1, height = 4097, tiles = BitSet(0, 4096))
  }

  it should "reject tiles outside of its bounds" in {
    an[IllegalArgumentException] should be thrownBy Footprint(width = 2, height = 2, tiles = BitSet(0, 3, 4))
  }

  it should "reject tiles that leave a side of its bounds empty" in {
    an[IllegalArgumentException] should be thrownBy Footprint(width = 2, height = 2, tiles = BitSet.empty)
    an[IllegalArgumentException] should be thrownBy Footprint(width = 3, height = 2, tiles = BitSet(3, 4, 5))
    an[IllegalArgumentException] should be thrownBy Footprint(width = 3, height = 2, tiles = BitSet(0, 1, 2))
    an[IllegalArgumentException] should be thrownBy Footprint(width = 3, height = 2, tiles = BitSet(1, 2, 4, 5))
    an[IllegalArgumentException] should be thrownBy Footprint(width = 3, height = 2, tiles = BitSet(0, 1, 3, 4))
  }

  it should "contain its tiles" in {
    offsetsOf(shape) shouldBe Set(
      TileOffset(dx = 0, dy = 0),
      TileOffset(dx = 1, dy = 0),
      TileOffset(dx = 2, dy = 0),
      TileOffset(dx = 0, dy = 1)
    )

    shape.contains(TileOffset(dx = -1, dy = 0)) shouldBe false
    shape.contains(TileOffset(dx = 3, dy = 0)) shouldBe false
    shape.contains(TileOffset(dx = 0, dy = -1)) shouldBe false
    shape.contains(TileOffset(dx = 0, dy = 2)) shouldBe false
  }

  it should "list the offsets of its tiles in tile order" in {
    shape.offsets shouldBe Vector(
      TileOffset(dx = 0, dy = 0),
      TileOffset(dx = 1, dy = 0),
      TileOffset(dx = 2, dy = 0),
      TileOffset(dx = 0, dy = 1)
    )
    Footprint(width = 2, height = 3, tiles = BitSet(1, 2, 5)).offsets shouldBe Vector(
      TileOffset(dx = 1, dy = 0),
      TileOffset(dx = 0, dy = 1),
      TileOffset(dx = 1, dy = 2)
    )
  }

  it should "be oriented" in {
    shape.oriented(Rotated90) shouldBe Footprint(width = 2, height = 3, tiles = BitSet(0, 1, 3, 5))

    Orientation.values.foreach { orientation =>
      val oriented = shape.oriented(orientation)

      (oriented.width, oriented.height) shouldBe (if (orientation.swapsAxes) (2, 3) else (3, 2))
      offsetsOf(oriented) shouldBe offsetsOf(shape).map(offset =>
        orientation.transform(offset = offset, width = shape.width, height = shape.height)
      )
    }
  }

  it should "have eight distinct orientations of an asymmetric shape" in {
    Orientation.values.map(shape.oriented).distinct.length shouldBe 8
  }

  it should "return to itself after four quarter turns" in {
    shape.oriented(Rotated90).oriented(Rotated90).oriented(Rotated90).oriented(Rotated90) shouldBe shape
  }

  it should "return to itself after mirroring twice" in {
    shape.oriented(Mirrored0).oriented(Mirrored0) shouldBe shape
  }
}
