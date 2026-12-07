package io.github.sndnv.owe.api.map

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class TileRectangleSpec extends AnyFlatSpec with Matchers {
  private val area = 6

  private val tiles = for (y <- 0 until area; x <- 0 until area) yield TileCoordinate(x = x, y = y)

  private val rectangles =
    for {
      y <- 0 until area
      x <- 0 until area
      height <- 1 to area - y
      width <- 1 to area - x
    } yield TileRectangle(origin = TileCoordinate(x = x, y = y), width = width, height = height)

  private def tilesOf(rectangle: TileRectangle): Set[TileCoordinate] =
    (for {
      y <- rectangle.origin.y until rectangle.origin.y + rectangle.height
      x <- rectangle.origin.x until rectangle.origin.x + rectangle.width
    } yield TileCoordinate(x = x, y = y)).toSet

  "A TileRectangle" should "reject empty rectangles" in {
    an[IllegalArgumentException] should be thrownBy TileRectangle(origin = TileCoordinate(x = 0, y = 0), width = 0, height = 1)
    an[IllegalArgumentException] should be thrownBy TileRectangle(origin = TileCoordinate(x = 0, y = 0), width = 1, height = 0)
    an[IllegalArgumentException] should be thrownBy TileRectangle(origin = TileCoordinate(x = 0, y = 0), width = -1, height = 1)
  }

  it should "reject rectangles past the map limits" in {
    an[IllegalArgumentException] should be thrownBy TileRectangle(origin = TileCoordinate(x = 4095, y = 0), width = 2, height = 1)
    an[IllegalArgumentException] should be thrownBy TileRectangle(origin = TileCoordinate(x = 0, y = 4095), width = 1, height = 2)

    TileRectangle(origin = TileCoordinate(x = 0, y = 0), width = 4096, height = 4096).width shouldBe 4096
    TileRectangle(origin = TileCoordinate(x = 4095, y = 4095), width = 1, height = 1).height shouldBe 1
  }

  it should "contain the tiles inside it" in {
    rectangles.foreach { rectangle =>
      tiles.filter(rectangle.contains) shouldBe tiles.filter(tilesOf(rectangle).contains)
    }
  }

  it should "contain the rectangles inside it" in {
    rectangles.foreach { rectangle =>
      val inside = tilesOf(rectangle)
      rectangles.filter(rectangle.contains) shouldBe rectangles.filter(other => tilesOf(other).subsetOf(inside))
    }
  }

  it should "intersect the rectangles that share tiles with it" in {
    rectangles.foreach { rectangle =>
      val inside = tilesOf(rectangle)
      rectangles.filter(rectangle.intersects) shouldBe rectangles.filter(other => tilesOf(other).exists(inside.contains))
    }
  }
}
