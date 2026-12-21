package io.github.sndnv.owe.simulation.movement

import io.github.sndnv.owe.api.map.MapSize
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class FlowFieldsSpec extends AnyFlatSpec with Matchers {
  import GridSearchSpec.Boat
  import GridSearchSpec.Carter
  import GridSearchSpec.Fixture
  import GridSearchSpec.OnLand
  import GridSearchSpec.OnWater
  import GridSearchSpec.Walker
  import GridSearchSpec.tile

  "FlowFields" should "keep one field per layer, profile and goal until a chunk it read or a neighbour of one changes" in {
    val fixture = Fixture(MapSize(width = 64, height = 32))
    fixture.paint(layer = OnWater, at = tile(10, 8), value = 1)
    val fields =
      FlowFields(size = fixture.mapSize, registry = fixture.registry, tiles = fixture.tiles, gridOf = fixture.search.gridOf)
    val near = FlowFields.Key(layer = OnLand, profile = Walker, goal = tile(5, 8))
    val boat = FlowFields.Key(layer = OnWater, profile = Boat, goal = tile(5, 8))
    val first = fields.fieldOf(near)

    first.next(tile(10, 8)) shouldBe FlowField.Next.Toward(tile(9, 8))
    fields.fieldOf(boat).next(tile(10, 8)) shouldBe FlowField.Next.Unreachable
    fields.fieldOf(near) should be theSameInstanceAs first
    fields.cached shouldBe Vector(near, boat)
    (0 until 8).map(first.dependsOn) shouldBe Vector(true, true, false, false, true, false, false, false)

    fields.invalidate(layers = Vector(OnLand), chunk = 2)
    fields.invalidate(layers = Vector(OnLand, OnWater), chunk = 5)
    fields.cached shouldBe Vector(near, boat)
    fields.invalidate(layers = Vector(OnWater), chunk = 0)
    fields.cached shouldBe Vector(near)
    fields.invalidate(layers = Vector(OnLand), chunk = 4)
    fields.cached shouldBe Vector.empty
    fields.fieldOf(near) should not be theSameInstanceAs(first)
  }

  they should "order their keys by layer, then profile, then goal" in {
    val keys = for {
      layer <- Vector(OnWater, OnLand)
      profile <- Vector(Carter, Boat, Walker)
      goal <- Vector(tile(3, 1), tile(0, 2), tile(5, 0))
    } yield FlowFields.Key(layer = layer, profile = profile, goal = goal)

    keys.sorted shouldBe keys.sortBy(key => (key.layer, key.profile, key.goal))
    keys.map(key => Ordering[FlowFields.Key].compare(key, key.copy())).distinct shouldBe Vector(0)
  }

  they should "keep only the fields in use and forget every field when cleared" in {
    val fixture = Fixture(MapSize(width = 64, height = 32))
    val fields =
      FlowFields(size = fixture.mapSize, registry = fixture.registry, tiles = fixture.tiles, gridOf = fixture.search.gridOf)
    val keys =
      Vector(tile(40, 20), tile(5, 8), tile(60, 2)).map(goal => FlowFields.Key(layer = OnLand, profile = Walker, goal = goal))
    keys.foreach(fields.fieldOf)

    fields.cached shouldBe keys.sortBy(_.goal)
    fields.retain(Vector(keys(2), keys(0), keys(2)))
    fields.cached shouldBe Vector(keys(0), keys(2)).sortBy(_.goal)
    fields.clear()
    fields.cached shouldBe Vector.empty
  }
}
