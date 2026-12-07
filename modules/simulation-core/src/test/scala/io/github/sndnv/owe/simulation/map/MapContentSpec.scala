package io.github.sndnv.owe.simulation.map

import io.github.sndnv.owe.api.map.MapSize
import io.github.sndnv.owe.api.map.TileCoordinate
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class MapContentSpec extends AnyFlatSpec with Matchers {
  private val mapSize = MapSize(width = 3, height = 2)

  "MapContent" should "list the tiles of a map in row-major order" in {
    MapContent.rowMajor(mapSize) shouldBe Vector(
      TileCoordinate(x = 0, y = 0),
      TileCoordinate(x = 1, y = 0),
      TileCoordinate(x = 2, y = 0),
      TileCoordinate(x = 0, y = 1),
      TileCoordinate(x = 1, y = 1),
      TileCoordinate(x = 2, y = 1)
    )
  }

  it should "build flat maps" in {
    MapContent.flat(mapSize) shouldBe MapContent(size = mapSize, heights = Vector.fill(6)(0), layers = Vector.empty)
  }

  it should "build maps from a height function" in {
    MapContent.generate(mapSize)(tile => tile.x - tile.y * 4) shouldBe
      MapContent(size = mapSize, heights = Vector(0, 1, 2, -4, -3, -2), layers = Vector.empty)
  }
}
