package io.github.sndnv.owe.simulation.map

import io.github.sndnv.owe.api.core.FactionId
import io.github.sndnv.owe.api.core.Fixed
import io.github.sndnv.owe.api.core.SpaceId
import io.github.sndnv.owe.api.core.Tick
import io.github.sndnv.owe.api.entity.EntityId
import io.github.sndnv.owe.api.entity.Phase
import io.github.sndnv.owe.api.map.Footprint
import io.github.sndnv.owe.api.map.MapSize
import io.github.sndnv.owe.api.map.Orientation
import io.github.sndnv.owe.api.map.TileCoordinate
import io.github.sndnv.owe.api.map.TileOffset
import io.github.sndnv.owe.api.module.migration.ColumnState
import io.github.sndnv.owe.api.placement.Candidate
import io.github.sndnv.owe.api.placement.Condition
import io.github.sndnv.owe.api.placement.Condition.AllOf
import io.github.sndnv.owe.api.placement.Condition.AnyOf
import io.github.sndnv.owe.api.placement.Condition.Attached
import io.github.sndnv.owe.api.placement.Condition.Comparison
import io.github.sndnv.owe.api.placement.Condition.Cost
import io.github.sndnv.owe.api.placement.Condition.Custom
import io.github.sndnv.owe.api.placement.Condition.Flat
import io.github.sndnv.owe.api.placement.Condition.Free
import io.github.sndnv.owe.api.placement.Condition.Height
import io.github.sndnv.owe.api.placement.Condition.InBounds
import io.github.sndnv.owe.api.placement.Condition.Layer
import io.github.sndnv.owe.api.placement.Condition.Near
import io.github.sndnv.owe.api.placement.Condition.Not
import io.github.sndnv.owe.api.placement.Condition.Quantifier
import io.github.sndnv.owe.api.placement.Condition.Tiles
import io.github.sndnv.owe.api.placement.Placement
import io.github.sndnv.owe.api.placement.PlacementCondition
import io.github.sndnv.owe.api.system.SystemView
import io.github.sndnv.owe.simulation.context.BoundReadContext
import io.github.sndnv.owe.simulation.log.LogSink
import io.github.sndnv.owe.simulation.movement.MovementRegistry
import io.github.sndnv.owe.simulation.store.EntityStore
import io.github.sndnv.owe.simulation.store.EntityTypeRegistry
import org.scalactic.source.Position
import org.scalatest.Assertion
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import scala.collection.immutable.BitSet
import scala.collection.mutable
import scala.util.Random

class PlacementConditionsSpec extends AnyFlatSpec with Matchers {
  import PlacementConditionsSpec.Fixture
  import PlacementConditionsSpec.Recording

  "PlacementConditions" should "run the engine's checks before the type's conditions" in {
    val fixture = Fixture(Height(min = 5, max = 5))
    fixture.wall(x = 3, y = 5)

    fixture.check(TileCoordinate(x = 18, y = 5)) shouldBe Some("in-bounds")
    fixture.check(TileCoordinate(x = 2, y = 5)) shouldBe Some("free")
    fixture.check(TileCoordinate(x = 2, y = 8)) shouldBe Some("height")
    Fixture(AllOf(Vector.empty)).check(TileCoordinate(x = 2, y = 8)) shouldBe None
  }

  it should "check that selected tiles are on the map" in {
    val fixture = Fixture(InBounds(Tiles.Access, label = "reachable"))

    fixture.check(TileCoordinate(x = 0, y = 5)) shouldBe Some("reachable")
    fixture.check(TileCoordinate(x = 1, y = 5)) shouldBe None
  }

  it should "check that selected tiles are free" in {
    val access = Fixture(Free(Tiles.Access, label = "door"))
    access.wall(x = 1, y = 5)

    access.check(TileCoordinate(x = 2, y = 5)) shouldBe Some("door")
    access.check(TileCoordinate(x = 2, y = 6)) shouldBe None
    Fixture(Free(above)).check(TileCoordinate(x = 0, y = 0)) shouldBe Some("free")
  }

  it should "check that selected tiles are flat" in {
    Fixture(Flat()).check(TileCoordinate(x = 3, y = 5)) shouldBe Some("flat")
    Fixture(Flat(tolerance = 1)).check(TileCoordinate(x = 3, y = 5)) shouldBe None
    Fixture(Flat()).check(TileCoordinate(x = 6, y = 5)) shouldBe None
    Fixture(Flat(tiles = above)).check(TileCoordinate(x = 6, y = 0)) shouldBe Some("flat")
    Fixture(Flat(tiles = Tiles.Offsets(Vector(TileOffset(-1, 0))))).check(TileCoordinate(x = 6, y = 0)) shouldBe None
  }

  it should "check the heights of selected tiles" in {
    Fixture(Height(min = 2, max = 2)).check(TileCoordinate(x = 11, y = 5)) shouldBe None
    Fixture(Height(min = 2, max = 2)).check(TileCoordinate(x = 8, y = 5)) shouldBe Some("height")
    Fixture(Height(min = 0, max = 0)).check(TileCoordinate(x = 8, y = 5)) shouldBe Some("height")
    Fixture(Height(min = 0, max = 2)).check(TileCoordinate(x = 8, y = 5)) shouldBe None
    Fixture(Height(min = 0, max = 2, tiles = above)).check(TileCoordinate(x = 8, y = 0)) shouldBe Some("height")
  }

  it should "compare layer values with every comparison" in {
    def check(comparison: Comparison, value: String): Option[String] =
      Fixture(Layer(layer = "test.count", comparison = comparison, value = value, tiles = origin))
        .check(TileCoordinate(x = 2, y = 3))

    check(Comparison.Equal, "302") shouldBe None
    check(Comparison.Equal, "303") shouldBe Some("layer")
    check(Comparison.NotEqual, "303") shouldBe None
    check(Comparison.NotEqual, "302") shouldBe Some("layer")
    check(Comparison.Less, "303") shouldBe None
    check(Comparison.Less, "302") shouldBe Some("layer")
    check(Comparison.LessOrEqual, "302") shouldBe None
    check(Comparison.LessOrEqual, "301") shouldBe Some("layer")
    check(Comparison.Greater, "301") shouldBe None
    check(Comparison.Greater, "302") shouldBe Some("layer")
    check(Comparison.GreaterOrEqual, "302") shouldBe None
    check(Comparison.GreaterOrEqual, "303") shouldBe Some("layer")
  }

  it should "compare layer values of every kind" in {
    def check(layer: String, comparison: Comparison, value: String, x: Int = 2): Option[String] =
      Fixture(Layer(layer = layer, comparison = comparison, value = value, tiles = origin)).check(TileCoordinate(x = x, y = 3))

    check(layer = "test.rate", comparison = Comparison.Equal, value = "2") shouldBe None
    check(layer = "test.rate", comparison = Comparison.Greater, value = "1.5") shouldBe None
    check(layer = "test.rate", comparison = Comparison.Less, value = "1.5") shouldBe Some("layer")
    check(layer = "test.total", comparison = Comparison.Equal, value = "2000") shouldBe None
    check(layer = "test.total", comparison = Comparison.Equal, value = "2001") shouldBe Some("layer")
    check(layer = "test.since", comparison = Comparison.Equal, value = "3") shouldBe None
    check(layer = "test.since", comparison = Comparison.Less, value = "3") shouldBe Some("layer")
    check(layer = "test.owner", comparison = Comparison.NotEqual, value = "empty") shouldBe None
    check(layer = "test.owner", comparison = Comparison.Equal, value = "empty") shouldBe Some("layer")
    check(layer = "test.owner", comparison = Comparison.Equal, value = "empty", x = 12) shouldBe None
    check(layer = "test.open", comparison = Comparison.Equal, value = "true") shouldBe None
    check(layer = "test.open", comparison = Comparison.Equal, value = "false") shouldBe Some("layer")
    check(layer = "test.open", comparison = Comparison.NotEqual, value = "false") shouldBe None
    check(layer = "test.open", comparison = Comparison.Equal, value = "true", x = 3) shouldBe Some("layer")
  }

  it should "quantify layer comparisons over the selected tiles" in {
    def check(value: String, quantifier: Quantifier, tiles: Tiles = Tiles.Footprint): Option[String] =
      Fixture(
        Layer(
          layer = "test.count",
          comparison = Comparison.GreaterOrEqual,
          value = value,
          quantifier = quantifier,
          tiles = tiles
        )
      ).check(TileCoordinate(x = 2, y = 3))
    val partlyOutside = Tiles.Offsets(Vector(TileOffset(0, 0), TileOffset(0, -10)))

    check("302", Quantifier.EveryTile) shouldBe None
    check("303", Quantifier.EveryTile) shouldBe Some("layer")
    check("402", Quantifier.AnyTile) shouldBe None
    check("403", Quantifier.AnyTile) shouldBe Some("layer")
    check(value = "302", quantifier = Quantifier.EveryTile, tiles = partlyOutside) shouldBe Some("layer")
    check(value = "302", quantifier = Quantifier.AnyTile, tiles = partlyOutside) shouldBe None
    check(value = "303", quantifier = Quantifier.AnyTile, tiles = partlyOutside) shouldBe Some("layer")
  }

  it should "rotate relative tiles with the orientation" in {
    val origin = TileCoordinate(x = 8, y = 8)

    Orientation.values.foreach { orientation =>
      val offset = orientation.transform(offset = TileOffset(0, -1), width = 3, height = 2)
      val expected = (origin.y + offset.dy) * 100 + origin.x + offset.dx
      def check(value: Int): Option[String] =
        Fixture(Layer(layer = "test.count", comparison = Comparison.Equal, value = value.toString, tiles = above))
          .check(origin, orientation)

      withClue(s"orientation = [$orientation]") {
        check(expected) shouldBe None
        check(expected + 1) shouldBe Some("layer")
      }
    }
  }

  it should "find entities near the selected tiles" in {
    val random = Random(7L)
    val walls = Vector.fill(40)(TileCoordinate(x = random.nextInt(20), y = random.nextInt(20))).distinct

    (0 to 3).foreach { distance =>
      Seq(Tiles.Footprint, Tiles.Access).foreach { selection =>
        val fixture = Fixture(Near(types = Vector("test.wall"), distance = distance, tiles = selection))
        walls.foreach(wall => fixture.wall(wall.x, wall.y))
        val sampler = Random(distance.toLong)

        (0 until 100).foreach { _ =>
          val origin = TileCoordinate(x = sampler.nextInt(18), y = sampler.nextInt(19))
          val orientation = Orientation.fromOrdinal(sampler.nextInt(8))
          val oriented = fixture.placement.oriented(0, orientation)
          val footprint = oriented.footprint.tiles.toVector.map { bit =>
            (origin.x + bit % oriented.footprint.width, origin.y + bit / oriented.footprint.width)
          }
          val tiles = selection match {
            case Tiles.Access => oriented.access.map(offset => (origin.x + offset.dx, origin.y + offset.dy))
            case _            => footprint
          }
          val fits = footprint.forall((x, y) => x < 20 && y < 20 && !walls.contains(TileCoordinate(x = x, y = y)))
          val close =
            walls.exists(wall => tiles.exists((x, y) => Math.max(Math.abs(x - wall.x), Math.abs(y - wall.y)) <= distance))

          if (fits) fixture.check(origin, orientation) shouldBe Option.when(!close)("near"): Unit
        }
      }
    }
  }

  it should "not find entities near tiles that are far outside of the map" in {
    Fixture(Near(types = Vector("test.wall"), distance = 1, tiles = Tiles.Offsets(Vector(TileOffset(0, -5)))))
      .check(TileCoordinate(x = 2, y = 2)) shouldBe Some("near")
    Fixture(Near(types = Vector("test.wall"), distance = 1, tiles = Tiles.Offsets(Vector(TileOffset(30, 0)))))
      .check(TileCoordinate(x = 2, y = 2)) shouldBe Some("near")
    Fixture(Near(types = Vector("test.wall"), distance = 1, tiles = Tiles.Access)).check(TileCoordinate(x = 2, y = 2)) shouldBe
      Some("near")
    Fixture(Near(types = Vector("test.wall"), distance = 0, tiles = Tiles.Offsets(Vector(TileOffset(-1, 0)))))
      .check(TileCoordinate(x = 0, y = 2)) shouldBe Some("near")

    val unreachable = Fixture(Near(types = Vector("test.wall"), distance = 3, tiles = Tiles.Access), access = Vector.empty)
    unreachable.wall(x = 1, y = 2)
    unreachable.check(TileCoordinate(x = 2, y = 2)) shouldBe Some("near")
    Fixture(InBounds(Tiles.Access), access = Vector.empty).check(TileCoordinate(x = 0, y = 2)) shouldBe None
  }

  it should "treat the edges of the map, of ranges and of entities exactly" in {
    Fixture(AllOf(Vector.empty)).check(TileCoordinate(x = 2, y = 19)) shouldBe Some("in-bounds")
    Fixture(Flat(tolerance = 2)).check(TileCoordinate(x = 3, y = 5)) shouldBe None
    Fixture(Layer(layer = "test.count", comparison = Comparison.LessOrEqual, value = "303", tiles = origin))
      .check(TileCoordinate(x = 2, y = 3)) shouldBe None
    Fixture(Free(Tiles.Offsets(Vector(TileOffset(0, 0), TileOffset(0, -10))))).check(TileCoordinate(x = 2, y = 3)) shouldBe
      Some("free")

    val halls = Fixture(Near(Vector("test.hall"), 1))
    halls.hall(x = 6, y = 2)
    halls.check(TileCoordinate(x = 2, y = 2)) shouldBe Some("near")
    halls.check(TileCoordinate(x = 3, y = 2)) shouldBe None

    val wide = Fixture(Near(Vector("test.wall"), 3), size = MapSize(width = 4096, height = 16))
    wide.wall(x = 4095, y = 3)
    wide.check(TileCoordinate(x = 4092, y = 1)) shouldBe None

    val tall = Fixture(Near(Vector("test.wall"), 3), size = MapSize(width = 16, height = 4096))
    tall.wall(x = 3, y = 4095)
    tall.check(TileCoordinate(x = 1, y = 4093)) shouldBe None
  }

  it should "evaluate the conditions of all compositions cheapest first, stopping at the first failure" in {
    val calls = mutable.ListBuffer.empty[String]
    val placementConditions = Seq(
      Recording(name = "a", cost = Cost.Search, result = true, calls = calls),
      Recording(name = "b", cost = Cost.Constant, result = true, calls = calls),
      Recording(name = "c", cost = Cost.Tiles, result = true, calls = calls),
      Recording(name = "d", cost = Cost.Tiles, result = true, calls = calls),
      Recording(name = "e", cost = Cost.Tiles, result = false, calls = calls)
    )
    def check(condition: Condition): Option[String] = {
      calls.clear()
      Fixture(condition, placementConditions).check(TileCoordinate(x = 2, y = 2))
    }
    def custom(name: String): Condition = Custom(name, name)

    check(AllOf(Vector(custom("a"), custom("b"), custom("c"), custom("d")))) shouldBe None
    calls.toList shouldBe List("b", "c", "d", "a")

    check(AllOf(Vector(custom("a"), custom("e"), custom("b"), custom("c")))) shouldBe Some("e")
    calls.toList shouldBe List("b", "e")

    check(AllOf(Vector(AnyOf(Vector(custom("a"))), custom("b")))) shouldBe None
    calls.toList shouldBe List("b", "a")

    check(AllOf(Vector(Not(custom("a")), custom("e")))) shouldBe Some("e")
    calls.toList shouldBe List("e")

    check(AllOf(Vector(custom("c"), AllOf(Vector.empty), custom("b")))) shouldBe None
    calls.toList shouldBe List("b", "c")
  }

  it should "evaluate the conditions of any compositions cheapest first, stopping at the first success" in {
    val calls = mutable.ListBuffer.empty[String]
    val placementConditions = Seq(
      Recording(name = "a", cost = Cost.Search, result = true, calls = calls),
      Recording(name = "b", cost = Cost.Constant, result = false, calls = calls),
      Recording(name = "e", cost = Cost.Tiles, result = false, calls = calls)
    )
    def check(condition: Condition): Option[String] = {
      calls.clear()
      Fixture(condition, placementConditions).check(TileCoordinate(x = 2, y = 2))
    }

    check(AnyOf(Vector(Custom("a", "a"), Custom("e", "e"), Custom("b", "b")))) shouldBe None
    calls.toList shouldBe List("b", "e", "a")

    check(AnyOf(Vector(Custom("e", "e"), Custom("b", "b")), label = "either")) shouldBe Some("either")
    calls.toList shouldBe List("b", "e")

    check(Not(Custom("a", "a"), label = "never")) shouldBe Some("never")
    check(Not(Custom("b", "b"))) shouldBe None
  }

  it should "order the engine's conditions by cost" in {
    val failing = Vector(
      Near(types = Vector("test.wall"), distance = 0, label = "close"),
      Free(Tiles.Access, label = "door"),
      InBounds(Tiles.Access, label = "reachable")
    )

    Fixture(AllOf(failing)).check(TileCoordinate(x = 0, y = 2)) shouldBe Some("reachable")

    val blocked = Fixture(AllOf(failing))
    blocked.wall(x = 0, y = 2)
    blocked.check(TileCoordinate(x = 1, y = 2)) shouldBe Some("door")

    Fixture(AllOf(failing)).check(TileCoordinate(x = 1, y = 2)) shouldBe Some("close")

    val tilesCost =
      Vector(
        Layer(layer = "test.count", comparison = Comparison.Less, value = "0", label = "lay"),
        Height(min = 5, max = 5, label = "high"),
        Flat(tiles = above)
      )
    Fixture(AllOf(tilesCost)).check(TileCoordinate(x = 2, y = 2)) shouldBe Some("lay")
    Fixture(AllOf(tilesCost.reverse)).check(TileCoordinate(x = 2, y = 0)) shouldBe Some("flat")
  }

  it should "give custom conditions the view and the candidate" in {
    val seen = mutable.ListBuffer.empty[String]
    val custom = new PlacementCondition {
      override val name: String = "test.seeing"
      override val cost: Cost = Cost.Custom
      override def check(view: SystemView, candidate: Candidate, planned: Vector[Candidate]): Boolean = {
        seen += s"${view.occupant(TileCoordinate(x = 1, y = 2))} ${candidate.origin} ${candidate.orientation} ${candidate.faction} ${planned.size}"
        true
      }
    }
    val fixture = Fixture(Custom("test.seeing", "seeing"), Seq(custom))
    val wall = fixture.wall(x = 1, y = 2)

    fixture.check(TileCoordinate(x = 2, y = 2), Orientation.Mirrored0) shouldBe None
    seen.toList shouldBe List(s"$wall ${TileCoordinate(x = 2, y = 2)} Mirrored0 ${FactionId.Empty} 0")
  }

  it should "reject candidates that cannot be placed" in {
    val fixture = Fixture(AllOf(Vector.empty))

    an[IllegalArgumentException] should be thrownBy fixture.evaluator.check(
      tiles = fixture.tiles,
      view = fixture.view,
      candidate = Candidate(
        entityType = TestPlaceables.Crate,
        origin = TileCoordinate(x = 2, y = 2),
        orientation = Orientation.Rotated0,
        variant = 0,
        faction = FactionId.Empty
      ),
      planned = PlannedPlacements.Empty
    )
    an[IllegalArgumentException] should be thrownBy fixture.evaluator.check(
      tiles = fixture.tiles,
      view = fixture.view,
      candidate = Candidate(
        entityType = TestPlaceables.Hut,
        origin = TileCoordinate(x = 2, y = 2),
        orientation = Orientation.Rotated0,
        variant = 0,
        faction = FactionId.Empty
      ),
      planned = PlannedPlacements.Empty
    )
    an[IllegalArgumentException] should be thrownBy fixture.check(TileCoordinate(x = 2, y = 2), variant = 1)
  }

  it should "reject invalid conditions" in {
    def rejects(condition: Condition, placementConditions: Seq[PlacementCondition] = Seq.empty)(using Position): Assertion =
      an[IllegalArgumentException] should be thrownBy Fixture(condition, placementConditions)
    def overflows(condition: Condition)(using Position): Assertion =
      an[ArithmeticException] should be thrownBy Fixture(condition)
    val calls = mutable.ListBuffer.empty[String]

    rejects(Layer(layer = "test.unknown", comparison = Comparison.Equal, value = "1"))
    rejects(Layer(layer = "test.count", comparison = Comparison.Equal, value = "a"))
    overflows(Layer(layer = "test.count", comparison = Comparison.Equal, value = "99999999999"))
    rejects(Layer(layer = "test.rate", comparison = Comparison.Equal, value = "a"))
    rejects(Layer(layer = "test.rate", comparison = Comparison.Equal, value = "40000"))
    rejects(Layer(layer = "test.total", comparison = Comparison.Equal, value = "a"))
    rejects(Layer(layer = "test.since", comparison = Comparison.Equal, value = "-1"))
    rejects(Layer(layer = "test.owner", comparison = Comparison.Equal, value = "3"))
    rejects(Layer(layer = "test.owner", comparison = Comparison.Less, value = "empty"))
    rejects(Layer(layer = "test.open", comparison = Comparison.Equal, value = "maybe"))
    rejects(Layer(layer = "test.open", comparison = Comparison.Greater, value = "true"))
    rejects(Near(Vector("test.unknown"), 1))
    rejects(Near(Vector.empty, 1))
    rejects(Near(Vector("test.wall"), -1))
    rejects(Near(types = Vector("test.wall"), distance = MapSize.MaxDimension + 1))
    rejects(Flat(tolerance = -1))
    rejects(Height(min = 2, max = 1))
    rejects(Custom("test.unknown", "unknown"))
    rejects(Attached())
    rejects(Not(AnyOf(Vector(Free(), Attached(label = "on-road")))))
    rejects(AnyOf(Vector.empty))
    rejects(Free(Tiles.Offsets(Vector.empty)))
    rejects(InBounds(Tiles.Offsets(Vector.empty)))
    rejects(Flat(tiles = Tiles.Offsets(Vector.empty)))
    rejects(Height(min = 0, max = 1, tiles = Tiles.Offsets(Vector.empty)))
    rejects(Layer(layer = "test.count", comparison = Comparison.Equal, value = "1", tiles = Tiles.Offsets(Vector.empty)))
    rejects(Near(types = Vector("test.wall"), distance = 1, tiles = Tiles.Offsets(Vector.empty)))
    rejects(AllOf(Vector(Not(AnyOf(Vector(Flat(tolerance = -1)))))))
    rejects(
      AllOf(Vector.empty),
      Seq(
        Recording(name = "same", cost = Cost.Constant, result = true, calls = calls),
        Recording(name = "same", cost = Cost.Tiles, result = true, calls = calls)
      )
    )
    rejects(AllOf(Vector.empty), Seq(Recording(name = "", cost = Cost.Constant, result = true, calls = calls)))

    noException should be thrownBy Fixture(
      AllOf(
        Vector(
          Height(min = 1, max = 1),
          Near(Vector("test.wall"), 0),
          Near(types = Vector("test.wall"), distance = MapSize.MaxDimension),
          Flat(tolerance = 0),
          Layer(layer = "test.since", comparison = Comparison.Equal, value = "0"),
          Layer(layer = "test.open", comparison = Comparison.NotEqual, value = "false"),
          Layer(layer = "test.owner", comparison = Comparison.NotEqual, value = "empty")
        )
      )
    )
  }

  private val above = Tiles.Offsets(Vector(TileOffset(0, -1)))
  private val origin = Tiles.Offsets(Vector(TileOffset(0, 0)))
}

object PlacementConditionsSpec {
  val mapSize: MapSize = MapSize(width = 20, height = 20)

  def contentOf(size: MapSize): MapContent = {
    val tiles = MapContent.rowMajor(size)
    MapContent
      .generate(size)(tile => if (tile.x >= 10) 2 else if (tile.x == 5) 1 else 0)
      .copy(layers =
        Vector(
          ColumnState.IntValues("test.count", tiles.map(tile => tile.y * 100 + tile.x)),
          ColumnState.FixedValues("test.rate", tiles.map(tile => Fixed.fromInt(tile.x))),
          ColumnState.LongValues("test.total", tiles.map(_.x.toLong * 1000L)),
          ColumnState.TickValues("test.since", tiles.map(tile => Tick(tile.y.toLong))),
          ColumnState.EntityIdValues(
            "test.owner",
            tiles.map(tile => if (tile.x < 10) EntityId(index = tile.x, generation = 0) else EntityId.Empty)
          ),
          ColumnState.BooleanValues("test.open", tiles.map(_.x % 2 == 0))
        )
      )
  }

  final class Probe(conditions: Condition, access: Vector[TileOffset])
      extends TestPlaceables.Idle(
        typeName = "test.probe",
        typePhase = Phase.Buildings,
        typePlacement = Some(
          Placement(
            variants = Vector(Placement.Variant(Footprint(width = 3, height = 2, tiles = BitSet(0, 1, 2, 3)), access = access)),
            orientations = Orientation.values.toVector,
            conditions = conditions
          )
        )
      )

  final class Recording(val name: String, val cost: Condition.Cost, result: Boolean, calls: mutable.ListBuffer[String])
      extends PlacementCondition {
    override def check(view: SystemView, candidate: Candidate, planned: Vector[Candidate]): Boolean = {
      calls += name
      result
    }
  }

  final class Fixture(
    conditions: Condition,
    placementConditions: Seq[PlacementCondition] = Seq.empty,
    access: Vector[TileOffset] = Vector(TileOffset(-1, 0)),
    size: MapSize = mapSize
  ) {
    val probe: Probe = Probe(conditions, access)
    val placement: Placement = probe.placement.getOrElse(Placement(Vector.empty))
    val registry: EntityTypeRegistry =
      EntityTypeRegistry(Seq(TestPlaceables.Wall, TestPlaceables.Hall, TestPlaceables.Crate, probe))
    val store: EntityStore = EntityStore(registry, initialCapacity = 4)
    val tiles: SpaceTiles = SpaceTiles(
      mapStore = MapStore(contentOf(size), TestLayers.registry),
      store = store,
      registry = registry,
      effects = EffectRegistry(Seq.empty, registry),
      movement = MovementRegistry(
        movementLayers = Seq.empty,
        costProfiles = Seq.empty,
        moduleTransitions = Seq.empty,
        tileLayers = TestLayers.registry,
        registry = registry
      ),
      space = SpaceId(0),
      seed = 0L
    )
    val evaluator: PlacementConditions =
      PlacementConditions(registry = registry, layers = TestLayers.registry, placementConditions = placementConditions)
    val view: BoundReadContext =
      BoundReadContext(store = store, viewSpace = SpaceId(0), spaceTiles = Some(tiles), sink = LogSink.Silent)

    def wall(x: Int, y: Int): EntityId =
      tiles.place(
        entityType = TestPlaceables.Wall,
        origin = TileCoordinate(x = x, y = y),
        orientation = Orientation.Rotated0,
        variant = 0,
        faction = FactionId.Empty
      )

    def hall(x: Int, y: Int): EntityId =
      tiles.place(
        entityType = TestPlaceables.Hall,
        origin = TileCoordinate(x = x, y = y),
        orientation = Orientation.Rotated0,
        variant = 0,
        faction = FactionId.Empty
      )

    def check(origin: TileCoordinate, orientation: Orientation = Orientation.Rotated0, variant: Int = 0): Option[String] = {
      view.bind(Tick(0L))
      try
        evaluator.check(
          tiles = tiles,
          view = view,
          candidate = Candidate(
            entityType = probe,
            origin = origin,
            orientation = orientation,
            variant = variant,
            faction = FactionId.Empty
          ),
          planned = PlannedPlacements.Empty
        )
      finally view.unbind()
    }
  }
}
