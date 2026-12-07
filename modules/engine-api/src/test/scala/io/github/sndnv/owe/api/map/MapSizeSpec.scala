package io.github.sndnv.owe.api.map

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class MapSizeSpec extends AnyFlatSpec with Matchers {
  private val mapSize = MapSize(width = 40, height = 20)

  private val tiles = for (y <- 0 until mapSize.height; x <- 0 until mapSize.width) yield TileCoordinate(x = x, y = y)

  "A MapSize" should "reject sizes outside of the map limits" in {
    an[IllegalArgumentException] should be thrownBy MapSize(width = 0, height = 1)
    an[IllegalArgumentException] should be thrownBy MapSize(width = 1, height = 0)
    an[IllegalArgumentException] should be thrownBy MapSize(width = 4097, height = 1)
    an[IllegalArgumentException] should be thrownBy MapSize(width = 1, height = 4097)

    MapSize(width = 4096, height = 4096).chunkCount shouldBe 65536
  }

  it should "provide its bounds" in {
    mapSize.bounds shouldBe TileRectangle(origin = TileCoordinate(x = 0, y = 0), width = 40, height = 20)
  }

  it should "be split into chunks" in {
    Seq(1 -> 1, 16 -> 1, 17 -> 2, 160 -> 10, 4096 -> 256).foreach { (dimension, chunks) =>
      MapSize(width = dimension, height = 1).chunkColumns shouldBe chunks
      MapSize(width = 1, height = dimension).chunkRows shouldBe chunks
    }

    mapSize.chunkColumns shouldBe 3
    mapSize.chunkRows shouldBe 2
    mapSize.chunkCount shouldBe 6
  }

  it should "index its chunks row by row" in {
    tiles.map(mapSize.chunkIndex).distinct shouldBe (0 until 6)

    (0 until mapSize.chunkCount).foreach { chunk =>
      tiles.filter(mapSize.chunkBounds(chunk).contains) shouldBe tiles.filter(mapSize.chunkIndex(_) == chunk)
    }
  }

  it should "clip the chunks at its edges" in {
    mapSize.chunkBounds(0) shouldBe TileRectangle(origin = TileCoordinate(x = 0, y = 0), width = 16, height = 16)
    mapSize.chunkBounds(2) shouldBe TileRectangle(origin = TileCoordinate(x = 32, y = 0), width = 8, height = 16)
    mapSize.chunkBounds(3) shouldBe TileRectangle(origin = TileCoordinate(x = 0, y = 16), width = 16, height = 4)
    mapSize.chunkBounds(5) shouldBe TileRectangle(origin = TileCoordinate(x = 32, y = 16), width = 8, height = 4)
  }

  it should "give every tile of a chunk its own index inside the chunk" in {
    tiles.filter(mapSize.chunkIndex(_) == 0).map(_.indexInChunk) shouldBe (0 until 256)

    (0 until mapSize.chunkCount).foreach { chunk =>
      val indices = tiles.filter(mapSize.chunkIndex(_) == chunk).map(_.indexInChunk)
      indices.distinct shouldBe indices
      indices.forall(index => index >= 0 && index < 256) shouldBe true
    }
  }

  it should "reject tiles outside of the map" in {
    an[IllegalArgumentException] should be thrownBy mapSize.chunkIndex(TileCoordinate(x = 40, y = 0))
    an[IllegalArgumentException] should be thrownBy mapSize.chunkIndex(TileCoordinate(x = 0, y = 20))
  }

  it should "reject unknown chunks" in {
    an[IllegalArgumentException] should be thrownBy mapSize.chunkBounds(-1)
    an[IllegalArgumentException] should be thrownBy mapSize.chunkBounds(6)
  }
}
