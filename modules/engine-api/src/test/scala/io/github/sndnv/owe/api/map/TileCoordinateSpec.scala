package io.github.sndnv.owe.api.map

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class TileCoordinateSpec extends AnyFlatSpec with Matchers {
  private val area = for (y <- 0 until 64; x <- 0 until 64) yield TileCoordinate(x = x, y = y)

  "A TileCoordinate" should "pack its y in the high bits and its x in the low bits" in {
    val coordinate = TileCoordinate(x = 7, y = 3)

    coordinate.x shouldBe 7
    coordinate.y shouldBe 3
    coordinate.value shouldBe ((3 << 16) | 7)
  }

  it should "support the full coordinate range" in {
    TileCoordinate(x = 0, y = 0).value shouldBe 0
    TileCoordinate(x = 4095, y = 4095).x shouldBe 4095
    TileCoordinate(x = 4095, y = 4095).y shouldBe 4095
  }

  it should "reject coordinates outside of the map limits" in {
    an[IllegalArgumentException] should be thrownBy TileCoordinate(x = -1, y = 0)
    an[IllegalArgumentException] should be thrownBy TileCoordinate(x = 4096, y = 0)
    an[IllegalArgumentException] should be thrownBy TileCoordinate(x = 0, y = -1)
    an[IllegalArgumentException] should be thrownBy TileCoordinate(x = 0, y = 4096)
  }

  it should "be created from valid values" in {
    TileCoordinate.fromValue(TileCoordinate(x = 7, y = 3).value) shouldBe TileCoordinate(x = 7, y = 3)
    TileCoordinate.fromValue(TileCoordinate(x = 4095, y = 4095).value) shouldBe TileCoordinate(x = 4095, y = 4095)
  }

  it should "reject invalid values" in {
    an[IllegalArgumentException] should be thrownBy TileCoordinate.fromValue(-1)
    an[IllegalArgumentException] should be thrownBy TileCoordinate.fromValue(4096)
    an[IllegalArgumentException] should be thrownBy TileCoordinate.fromValue(4096 << 16)
  }

  it should "be ordered by row, then by column" in {
    val edges = Seq(0, 1, 15, 16, 4095)
    val coordinates = for (x <- edges; y <- edges) yield TileCoordinate(x = x, y = y)

    coordinates.sorted shouldBe coordinates.sortBy(coordinate => (coordinate.y, coordinate.x))
  }

  it should "provide its Morton code" in {
    TileCoordinate(x = 0, y = 0).morton shouldBe 0
    TileCoordinate(x = 1, y = 0).morton shouldBe 1
    TileCoordinate(x = 0, y = 1).morton shouldBe 2
    TileCoordinate(x = 1, y = 1).morton shouldBe 3
    TileCoordinate(x = 2, y = 0).morton shouldBe 4
    TileCoordinate(x = 4095, y = 4095).morton shouldBe 0xffffff
  }

  it should "be created from its Morton code" in {
    area.map(coordinate => TileCoordinate.fromMorton(coordinate.morton)) shouldBe area
    area.map(_.morton).sorted shouldBe (0 until 4096)
    TileCoordinate.fromMorton(0xffffff) shouldBe TileCoordinate(x = 4095, y = 4095)
  }

  it should "reject invalid Morton codes" in {
    an[IllegalArgumentException] should be thrownBy TileCoordinate.fromMorton(0x1000000)
    an[IllegalArgumentException] should be thrownBy TileCoordinate.fromMorton(0x2000000)
    an[IllegalArgumentException] should be thrownBy TileCoordinate.fromMorton(-1)
  }

  it should "share its Morton code prefix with its chunk" in {
    area.foreach { coordinate =>
      coordinate.morton >>> 8 shouldBe TileCoordinate(x = coordinate.x / 16, y = coordinate.y / 16).morton
    }
  }

  it should "keep the tiles of each chunk together when ordered by Morton code" in {
    val chunks =
      area.sortBy(_.morton).grouped(256).map(_.map(coordinate => (coordinate.x / 16, coordinate.y / 16)).distinct).toSeq

    chunks shouldBe Seq(
      (0, 0),
      (1, 0),
      (0, 1),
      (1, 1),
      (2, 0),
      (3, 0),
      (2, 1),
      (3, 1),
      (0, 2),
      (1, 2),
      (0, 3),
      (1, 3),
      (2, 2),
      (3, 2),
      (2, 3),
      (3, 3)
    ).map(Seq(_))
  }

  it should "provide its index inside its chunk" in {
    TileCoordinate(x = 0, y = 0).indexInChunk shouldBe 0
    TileCoordinate(x = 15, y = 0).indexInChunk shouldBe 15
    TileCoordinate(x = 0, y = 1).indexInChunk shouldBe 16
    TileCoordinate(x = 15, y = 15).indexInChunk shouldBe 255
    TileCoordinate(x = 16, y = 16).indexInChunk shouldBe 0
    TileCoordinate(x = 17, y = 33).indexInChunk shouldBe 17
    TileCoordinate(x = 4095, y = 4095).indexInChunk shouldBe 255
  }
}
