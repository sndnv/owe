package io.github.sndnv.owe.api.movement

import io.github.sndnv.owe.api.entity.EntityId
import io.github.sndnv.owe.api.map.TileCoordinate
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class GoalSpec extends AnyFlatSpec with Matchers {
  "A Goal" should "go to a tile on a named layer" in {
    Goal.ToTile(layer = "test.road", tile = TileCoordinate(x = 1, y = 2)).tile shouldBe TileCoordinate(x = 1, y = 2)
    an[IllegalArgumentException] should be thrownBy Goal.ToTile(layer = "", tile = TileCoordinate(x = 1, y = 2))
  }

  it should "go to an entity" in {
    Goal.ToEntity(EntityId.fromValue(4L)).entity shouldBe EntityId.fromValue(4L)
    an[IllegalArgumentException] should be thrownBy Goal.ToEntity(EntityId.Empty)
  }

  it should "go to the best of distinct candidates within a maximum cost" in {
    val first = EntityId.fromValue(4L)
    val second = EntityId.fromValue(5L)

    Goal.BestOf(candidates = Vector(first, second), maxCost = 0L).candidates shouldBe Vector(first, second)
    Goal.BestOf(candidates = Vector(first), maxCost = 10L).maxCost shouldBe 10L
    an[IllegalArgumentException] should be thrownBy Goal.BestOf(candidates = Vector.empty, maxCost = 10L)
    an[IllegalArgumentException] should be thrownBy Goal.BestOf(candidates = Vector(first, first), maxCost = 10L)
    an[IllegalArgumentException] should be thrownBy Goal.BestOf(candidates = Vector(first, EntityId.Empty), maxCost = 10L)
    an[IllegalArgumentException] should be thrownBy Goal.BestOf(candidates = Vector(first), maxCost = -1L)
  }
}
