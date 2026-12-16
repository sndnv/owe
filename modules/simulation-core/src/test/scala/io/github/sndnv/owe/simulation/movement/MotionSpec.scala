package io.github.sndnv.owe.simulation.movement

import io.github.sndnv.owe.api.map.MapSize
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class MotionSpec extends AnyFlatSpec with Matchers {
  import GridSearchSpec.Fixture
  import GridSearchSpec.OnLand
  import GridSearchSpec.OnWater
  import GridSearchSpec.tile

  "A Motion" should "version the chunks of a path's tiles and of the corners of its diagonal steps" in {
    val fixture = Fixture(MapSize(width = 48, height = 32))
    val motion = Motion(size = fixture.mapSize, registry = fixture.registry, tiles = fixture.tiles, seed = 1L)
    def keyOf(layer: Int, x: Int, y: Int): Int = layer * fixture.mapSize.chunkCount + fixture.mapSize.chunkIndex(tile(x, y))
    def keysOf(steps: (Int, Int, Int)*): Vector[Int] =
      motion.keysOf(steps.toVector.map((layer, x, y) => motion.stepOf(layer = layer, tile = tile(x, y))))
    val corner = Vector(keyOf(OnLand, 15, 15), keyOf(OnLand, 16, 15), keyOf(OnLand, 15, 16), keyOf(OnLand, 16, 16)).sorted

    keysOf((OnLand, 15, 15), (OnLand, 16, 16)) shouldBe corner
    keysOf((OnLand, 16, 16), (OnLand, 15, 15)) shouldBe corner
    keysOf((OnLand, 16, 15), (OnLand, 15, 16)) shouldBe corner
    keysOf((OnLand, 14, 14), (OnLand, 15, 15)) shouldBe Vector(keyOf(OnLand, 14, 14))
    keysOf((OnLand, 15, 15), (OnLand, 16, 15), (OnLand, 16, 16)) shouldBe corner.filter(_ != keyOf(OnLand, 15, 16))
    keysOf((OnLand, 15, 15), (OnWater, 15, 15), (OnWater, 16, 15)) shouldBe
      Vector(keyOf(OnLand, 15, 15), keyOf(OnWater, 15, 15), keyOf(OnWater, 16, 15)).sorted
  }
}
