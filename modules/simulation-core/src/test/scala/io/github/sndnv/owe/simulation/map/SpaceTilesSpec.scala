package io.github.sndnv.owe.simulation.map

import io.github.sndnv.owe.api.core.FactionId
import io.github.sndnv.owe.api.core.SpaceId
import io.github.sndnv.owe.api.entity.EntityId
import io.github.sndnv.owe.api.entity.EntityType
import io.github.sndnv.owe.api.entity.Phase
import io.github.sndnv.owe.api.map.Footprint
import io.github.sndnv.owe.api.map.MapSize
import io.github.sndnv.owe.api.map.Orientation
import io.github.sndnv.owe.api.map.TileCoordinate
import io.github.sndnv.owe.api.map.TileRectangle
import io.github.sndnv.owe.api.placement.Placed
import io.github.sndnv.owe.api.placement.Placement
import io.github.sndnv.owe.simulation.SimulationCaches
import io.github.sndnv.owe.simulation.store.EntityStore
import io.github.sndnv.owe.simulation.store.EntityTypeRegistry
import org.scalactic.source.Position
import org.scalatest.Assertion
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import scala.collection.mutable
import scala.util.Random

class SpaceTilesSpec extends AnyFlatSpec with Matchers {
  import SpaceTilesSpec.Entry
  import SpaceTilesSpec.Fixture
  import SpaceTilesSpec.Stray
  import SpaceTilesSpec.mapSize
  import TestPlaceables.Crate
  import TestPlaceables.Hall
  import TestPlaceables.Hut
  import TestPlaceables.Wall
  import TestPlaceables.placeable

  "SpaceTiles" should "keep occupancy, the spatial index and faction counts consistent with brute force" in {
    val fixture = Fixture()
    val random = Random(42L)
    val live = mutable.ArrayBuffer.empty[Entry]
    var rejected = 0

    (0 until 400).foreach { step =>
      if (live.nonEmpty && random.nextInt(4) == 0) {
        val entry = live.remove(random.nextInt(live.size))
        fixture.tiles.remove(entry.id)
        fixture.store.despawn(entry.id)
      } else {
        val entityType = placeable(random.nextInt(placeable.size))
        val placement = entityType.placement.getOrElse(fail(s"Type [${entityType.name}] is not placeable"))
        val orientation = placement.orientations(random.nextInt(placement.orientations.size))
        val variant = random.nextInt(placement.variants.size)
        val origin = TileCoordinate(x = random.nextInt(mapSize.width), y = random.nextInt(mapSize.height))
        val faction = FactionId(random.nextInt(4))
        val footprint = placement.oriented(variant, orientation).footprint
        val tiles = footprint.tiles.toVector.map(bit => (origin.x + bit % footprint.width, origin.y + bit / footprint.width))
        val fits = tiles.forall((x, y) => x < mapSize.width && y < mapSize.height) &&
          tiles.forall((x, y) => !live.exists(_.tiles.contains(TileCoordinate(x = x, y = y))))
        if (fits) {
          val id = fixture.tiles.place(
            entityType = entityType,
            origin = origin,
            orientation = orientation,
            variant = variant,
            faction = faction
          )
          live += Entry(
            id = id,
            entityType = entityType,
            origin = origin,
            orientation = orientation,
            variant = variant,
            faction = faction,
            footprint = footprint,
            tiles = tiles.map((x, y) => TileCoordinate(x = x, y = y))
          )
        } else {
          an[IllegalArgumentException] should be thrownBy fixture.tiles.place(
            entityType = entityType,
            origin = origin,
            orientation = orientation,
            variant = variant,
            faction = faction
          )
          rejected += 1
        }
      }
      if (step % 10 == 9) verify(fixture = fixture, live = live.toVector, random = random)
    }

    live.size should be > 30
    rejected should be > 30
    fixture.store.alive.size shouldBe live.size
    val rebuilt = SpaceTiles(
      mapStore = fixture.mapStore,
      store = fixture.store,
      registry = fixture.registry,
      effects = fixture.effects,
      space = SpaceId(0)
    )
    rebuilt.rebuild()
    rebuilt.caches shouldBe fixture.tiles.caches
  }

  it should "count each change to a chunk once" in {
    val fixture = Fixture()

    val hall = fixture.tiles.place(
      entityType = Hall,
      origin = TileCoordinate(x = 14, y = 14),
      orientation = Orientation.Rotated0,
      variant = 0,
      faction = FactionId.Empty
    )

    fixture.mapStore.state.versions shouldBe Vector(1L, 1L, 0L, 0L, 0L, 0L, 0L, 0L, 0L, 0L, 0L, 0L)

    fixture.tiles.remove(hall)

    fixture.mapStore.state.versions shouldBe Vector(2L, 2L, 0L, 0L, 0L, 0L, 0L, 0L, 0L, 0L, 0L, 0L)
    fixture.tiles.occupant(TileCoordinate(x = 15, y = 14)) shouldBe EntityId.Empty
  }

  it should "describe its caches" in {
    val fixture = Fixture()

    val wall = fixture.tiles.place(
      entityType = Wall,
      origin = TileCoordinate(x = 17, y = 0),
      orientation = Orientation.Rotated0,
      variant = 0,
      faction = FactionId(2)
    )

    fixture.tiles.caches shouldBe SimulationCaches.Space(
      space = SpaceId(0),
      occupants = MapContent.rowMajor(mapSize).map(tile => if (tile == TileCoordinate(x = 17, y = 0)) wall else EntityId.Empty),
      index = Vector((1, "test.wall", wall)),
      factions = Vector((1, FactionId(2), 1)),
      effects = Vector.empty,
      children = Vector.empty
    )
  }

  it should "find entities whose footprint overlaps an area, not only their bounds" in {
    val fixture = Fixture()
    val hut = fixture.tiles.place(
      entityType = Hut,
      origin = TileCoordinate(x = 10, y = 10),
      orientation = Orientation.Rotated0,
      variant = 0,
      faction = FactionId.Empty
    )
    def found(area: TileRectangle): List[EntityId] = {
      val ids = mutable.ListBuffer.empty[EntityId]
      fixture.tiles.foreach(Hut, area)(ids += _)
      ids.toList
    }

    found(TileRectangle(origin = TileCoordinate(x = 10, y = 11), width = 1, height = 1)) shouldBe List(hut)
    found(TileRectangle(origin = TileCoordinate(x = 12, y = 11), width = 1, height = 1)) shouldBe Nil
    found(TileRectangle(origin = TileCoordinate(x = 0, y = 0), width = 50, height = 40)) shouldBe List(hut)
    found(TileRectangle(origin = TileCoordinate(x = 50, y = 0), width = 4, height = 4)) shouldBe Nil
    found(TileRectangle(origin = TileCoordinate(x = 0, y = 40), width = 4, height = 4)) shouldBe Nil
    found(TileRectangle(origin = TileCoordinate(x = 70, y = 0), width = 4, height = 4)) shouldBe Nil
    found(TileRectangle(origin = TileCoordinate(x = 0, y = 70), width = 4, height = 4)) shouldBe Nil
    found(TileRectangle(origin = TileCoordinate(x = 12, y = 11), width = 100, height = 100)) shouldBe Nil
    found(TileRectangle(origin = TileCoordinate(x = 10, y = 10), width = 100, height = 100)) shouldBe List(hut)
  }

  it should "reject placements it cannot make" in {
    val fixture = Fixture()
    def rejects(
      entityType: EntityType,
      origin: TileCoordinate,
      orientation: Orientation = Orientation.Rotated0,
      variant: Int = 0
    )(using
      Position
    ): Assertion =
      an[IllegalArgumentException] should be thrownBy fixture.tiles.place(
        entityType = entityType,
        origin = origin,
        orientation = orientation,
        variant = variant,
        faction = FactionId.Empty
      )

    rejects(Crate, TileCoordinate(x = 0, y = 0))
    rejects(Stray, TileCoordinate(x = 0, y = 0))
    rejects(entityType = Hut, origin = TileCoordinate(x = 0, y = 0), variant = 2)
    rejects(entityType = Hut, origin = TileCoordinate(x = 0, y = 0), variant = -1)
    rejects(entityType = Wall, origin = TileCoordinate(x = 0, y = 0), orientation = Orientation.Rotated90)
    rejects(Hut, TileCoordinate(x = 48, y = 0))
    rejects(Hut, TileCoordinate(x = 0, y = 39))
    fixture.store.alive shouldBe empty

    fixture.tiles.place(
      entityType = Wall,
      origin = TileCoordinate(x = 2, y = 0),
      orientation = Orientation.Rotated0,
      variant = 0,
      faction = FactionId.Empty
    ): Unit
    rejects(Hut, TileCoordinate(x = 0, y = 0))
    fixture.store.alive.size shouldBe 1
  }

  it should "reject invalid placements when rebuilding its caches" in {
    def rejects(edit: (Fixture, EntityId) => Unit)(using Position): Assertion = {
      val fixture = Fixture()
      fixture.tiles.place(
        entityType = Wall,
        origin = TileCoordinate(x = 0, y = 0),
        orientation = Orientation.Rotated0,
        variant = 0,
        faction = FactionId.Empty
      ): Unit
      val hut = fixture.tiles.place(
        entityType = Hut,
        origin = TileCoordinate(x = 5, y = 5),
        orientation = Orientation.Rotated0,
        variant = 0,
        faction = FactionId(1)
      )
      edit(fixture, hut)
      an[IllegalArgumentException] should be thrownBy SpaceTiles(
        mapStore = fixture.mapStore,
        store = fixture.store,
        registry = fixture.registry,
        effects = fixture.effects,
        space = SpaceId(0)
      )
        .rebuild()
    }
    def columns(fixture: Fixture, id: EntityId): EntityType.EngineColumns =
      fixture.store.typeOf(id).engineColumns.getOrElse(fail("Not placeable"))

    rejects((fixture, id) => fixture.store.set(column = columns(fixture, id).orientation, id = id, value = 8))
    rejects((fixture, id) => fixture.store.set(column = columns(fixture, id).orientation, id = id, value = -1))
    rejects((fixture, id) => fixture.store.set(column = columns(fixture, id).variant, id = id, value = 2))
    rejects((fixture, id) => fixture.store.set(column = columns(fixture, id).faction, id = id, value = -1))
    rejects((fixture, id) =>
      fixture.store.set(column = columns(fixture, id).origin, id = id, value = TileCoordinate(x = 48, y = 5).value)
    )
    rejects((fixture, id) => fixture.store.set(column = columns(fixture, id).origin, id = id, value = -1))
    rejects((fixture, id) =>
      fixture.store.set(column = columns(fixture, id).origin, id = id, value = TileCoordinate(x = 0, y = 0).value)
    )
    rejects { (fixture, _) =>
      val wall = fixture.store.spawn(Wall, SpaceId(0))
      fixture.store.set(column = columns(fixture, wall).orientation, id = wall, value = Orientation.Rotated90.ordinal)
    }
  }

  it should "only describe placed entities of its own space" in {
    val fixture = Fixture()
    val crate = fixture.store.spawn(Crate, SpaceId(0))
    val distant = fixture.store.spawn(Wall, SpaceId(1))

    an[IllegalArgumentException] should be thrownBy fixture.tiles.placementOf(crate)
    an[IllegalArgumentException] should be thrownBy fixture.tiles.placementOf(distant)
  }

  it should "describe placed entities" in {
    val fixture = Fixture()

    val hall = fixture.tiles.place(
      entityType = Hall,
      origin = TileCoordinate(x = 3, y = 4),
      orientation = Orientation.Rotated90,
      variant = 0,
      faction = FactionId(3)
    )

    fixture.tiles.placementOf(hall) shouldBe Placed(
      origin = TileCoordinate(x = 3, y = 4),
      orientation = Orientation.Rotated90,
      variant = 0,
      faction = FactionId(3),
      area = TileRectangle(origin = TileCoordinate(x = 3, y = 4), width = 2, height = 3),
      parent = EntityId.Empty,
      slot = 0
    )
    fixture.tiles.occupant(TileCoordinate(x = 4, y = 4)) shouldBe EntityId.Empty
    fixture.tiles.occupant(TileCoordinate(x = 3, y = 4)) shouldBe hall
  }

  it should "reject faction counts of unknown chunks" in {
    val fixture = Fixture()

    an[IllegalArgumentException] should be thrownBy fixture.tiles.factionCount(-1, FactionId(1))
    an[IllegalArgumentException] should be thrownBy fixture.tiles.factionCount(mapSize.chunkCount, FactionId(1))
    fixture.tiles.factionCount(mapSize.chunkCount - 1, FactionId(1)) shouldBe 0
  }

  private def verify(fixture: Fixture, live: Vector[Entry], random: Random): Unit = {
    val occupants = live.flatMap(entry => entry.tiles.map(_ -> entry.id)).toMap
    MapContent.rowMajor(mapSize).foreach { tile =>
      fixture.tiles.occupant(tile) shouldBe occupants.getOrElse(tile, EntityId.Empty)
    }
    live.foreach { entry =>
      fixture.tiles.placementOf(entry.id) shouldBe Placed(
        origin = entry.origin,
        orientation = entry.orientation,
        variant = entry.variant,
        faction = entry.faction,
        area = TileRectangle(origin = entry.origin, width = entry.footprint.width, height = entry.footprint.height),
        parent = EntityId.Empty,
        slot = 0
      )
    }
    (0 until 5).foreach { _ =>
      val area = TileRectangle(
        origin = TileCoordinate(x = random.nextInt(mapSize.width + 10), y = random.nextInt(mapSize.height + 10)),
        width = 1 + random.nextInt(20),
        height = 1 + random.nextInt(20)
      )
      placeable.foreach { entityType =>
        val found = mutable.ListBuffer.empty[EntityId]
        fixture.tiles.foreach(entityType, area)(found += _)
        found.toList shouldBe live
          .filter(entry => (entry.entityType eq entityType) && entry.tiles.exists(area.contains))
          .map(_.id)
          .sorted
      }
    }
    (0 until mapSize.chunkCount).foreach { chunk =>
      (1 to 3).foreach { faction =>
        fixture.tiles.factionCount(chunk, FactionId(faction)) shouldBe live.count { entry =>
          entry.faction == FactionId(faction) && entry.tiles.exists(mapSize.chunkIndex(_) == chunk)
        }
      }
      fixture.tiles.factionCount(chunk, FactionId.Empty) shouldBe 0
    }
  }
}

object SpaceTilesSpec {
  val mapSize: MapSize = MapSize(width = 50, height = 40)

  final case class Entry(
    id: EntityId,
    entityType: EntityType,
    origin: TileCoordinate,
    orientation: Orientation,
    variant: Int,
    faction: FactionId,
    footprint: Footprint,
    tiles: Vector[TileCoordinate]
  )

  final class Fixture {
    val registry: EntityTypeRegistry = EntityTypeRegistry(TestPlaceables.all)
    val store: EntityStore = EntityStore(registry, initialCapacity = 4)
    val mapStore: MapStore = MapStore(MapContent.flat(mapSize), LayerRegistry(Seq.empty))
    val effects: EffectRegistry = EffectRegistry(Seq.empty, registry)
    val tiles: SpaceTiles =
      SpaceTiles(mapStore = mapStore, store = store, registry = registry, effects = effects, space = SpaceId(0))
  }

  object Stray
      extends TestPlaceables.Idle(
        typeName = "test.stray",
        typePhase = Phase.Terrain,
        typePlacement = Some(Placement(Vector(Placement.Variant(Footprint.rectangle(width = 1, height = 1)))))
      )
}
