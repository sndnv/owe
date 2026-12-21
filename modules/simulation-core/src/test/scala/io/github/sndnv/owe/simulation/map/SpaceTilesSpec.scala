package io.github.sndnv.owe.simulation.map

import io.github.sndnv.owe.api.core.FactionId
import io.github.sndnv.owe.api.core.SpaceId
import io.github.sndnv.owe.api.core.Tick
import io.github.sndnv.owe.api.entity.EntityContext
import io.github.sndnv.owe.api.entity.EntityId
import io.github.sndnv.owe.api.entity.EntityType
import io.github.sndnv.owe.api.entity.Phase
import io.github.sndnv.owe.api.entity.WakeRequest
import io.github.sndnv.owe.api.map.Distance
import io.github.sndnv.owe.api.map.Footprint
import io.github.sndnv.owe.api.map.MapSize
import io.github.sndnv.owe.api.map.Orientation
import io.github.sndnv.owe.api.map.TileCoordinate
import io.github.sndnv.owe.api.map.TileLayer
import io.github.sndnv.owe.api.map.TileLayers
import io.github.sndnv.owe.api.map.TileRectangle
import io.github.sndnv.owe.api.movement.CostProfile
import io.github.sndnv.owe.api.movement.Goal
import io.github.sndnv.owe.api.movement.Hub
import io.github.sndnv.owe.api.movement.Location
import io.github.sndnv.owe.api.movement.Movement
import io.github.sndnv.owe.api.movement.MovementLayer
import io.github.sndnv.owe.api.movement.MovementStatus
import io.github.sndnv.owe.api.movement.NetworkId
import io.github.sndnv.owe.api.movement.Roaming
import io.github.sndnv.owe.api.movement.Transition
import io.github.sndnv.owe.api.placement.Placed
import io.github.sndnv.owe.api.placement.Placement
import io.github.sndnv.owe.simulation.SimulationCaches
import io.github.sndnv.owe.simulation.SimulationState
import io.github.sndnv.owe.simulation.movement.FlowFields
import io.github.sndnv.owe.simulation.movement.Hubs
import io.github.sndnv.owe.simulation.movement.MovementRegistry
import io.github.sndnv.owe.simulation.movement.PathSearch
import io.github.sndnv.owe.simulation.store.EntityStore
import io.github.sndnv.owe.simulation.store.EntityTypeRegistry
import org.scalactic.source.Position
import org.scalatest.Assertion
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import scala.collection.mutable
import scala.util.Random

class SpaceTilesSpec extends AnyFlatSpec with Matchers {
  import SpaceTilesSpec.Booth
  import SpaceTilesSpec.Cart
  import SpaceTilesSpec.Climber
  import SpaceTilesSpec.Entry
  import SpaceTilesSpec.Fixture
  import SpaceTilesSpec.Ground
  import SpaceTilesSpec.Lane
  import SpaceTilesSpec.Lawn
  import SpaceTilesSpec.Marks
  import SpaceTilesSpec.Networked
  import SpaceTilesSpec.Rambler
  import SpaceTilesSpec.Stall
  import SpaceTilesSpec.Stray
  import SpaceTilesSpec.Street
  import SpaceTilesSpec.Strider
  import SpaceTilesSpec.Wader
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
      movement = fixture.movement,
      space = SpaceId(0),
      seed = 0L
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
      children = Vector.empty,
      classes = Vector.empty,
      passages = Vector.empty,
      networks = Vector.empty,
      junctions = Vector.empty,
      attachments = Vector.empty,
      members = Vector.empty,
      queue = Vector.empty,
      walkers = Vector.empty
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
        movement = fixture.movement,
        space = SpaceId(0),
        seed = 0L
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

  it should "refresh networks and attachments only when asked and reject reads until then" in {
    val fixture = Networked()
    val lane = fixture.put(entityType = Lane, x = 3, y = 3)
    val stall = fixture.put(entityType = Stall, x = 4, y = 3)

    an[IllegalStateException] should be thrownBy fixture.tiles.networkOf(stall)
    an[IllegalStateException] should be thrownBy fixture.tiles.attachmentsOf(stall)
    an[IllegalStateException] should be thrownBy fixture.tiles.caches
    fixture.tiles.refreshNetworks() shouldBe Vector.empty
    fixture.tiles.networkOf(stall) shouldBe NetworkId(1)
    fixture.tiles.attachmentsOf(stall) shouldBe Vector(TileCoordinate(x = 3, y = 3))

    val remote = fixture.put(entityType = Stall, x = 20, y = 20)
    an[IllegalStateException] should be thrownBy fixture.tiles.networkOf(stall)
    fixture.tiles.refreshNetworks() shouldBe Vector.empty
    fixture.tiles.networkOf(remote) shouldBe NetworkId.Empty
    fixture.tiles.caches.members shouldBe Vector((Street.name, TileCoordinate(x = 3, y = 3), Vector(stall)))

    fixture.put(entityType = Lane, x = 0, y = 0): Unit
    fixture.tiles.refreshNetworks() shouldBe Vector(stall)
    fixture.tiles.networkOf(stall) shouldBe NetworkId(2)

    fixture.tiles.remove(lane)
    fixture.store.despawn(lane)
    fixture.tiles.refreshNetworks() shouldBe Vector(stall)
    fixture.tiles.networkOf(stall) shouldBe NetworkId.Empty
    fixture.tiles.attachmentsOf(stall) shouldBe Vector.empty

    fixture.tiles.remove(stall)
    fixture.store.despawn(stall)
    fixture.tiles.refreshNetworks() shouldBe Vector.empty
    fixture.tiles.caches.attachments shouldBe Vector((remote, Vector.empty, NetworkId.Empty))
    fixture.tiles.caches.members shouldBe Vector.empty
    fixture.tiles.caches.networks shouldBe Vector(MapContent.rowMajor(mapSize).map(tile => if (tile.value == 0) 1 else 0))
  }

  it should "forget the last member of a network that remains" in {
    val fixture = Networked()
    fixture.put(entityType = Lane, x = 3, y = 3): Unit
    val stall = fixture.put(entityType = Stall, x = 4, y = 3)
    fixture.tiles.refreshNetworks(): Unit

    fixture.tiles.caches.members shouldBe Vector((Street.name, TileCoordinate(x = 3, y = 3), Vector(stall)))
    fixture.tiles.remove(stall)
    fixture.store.despawn(stall)
    fixture.tiles.refreshNetworks() shouldBe Vector.empty
    fixture.tiles.caches.members shouldBe Vector.empty
  }

  it should "reject network reads of entities without attachments or in other spaces" in {
    val fixture = Networked()
    val lane = fixture.put(entityType = Lane, x = 3, y = 3)
    val elsewhere = fixture.store.spawn(Stall, SpaceId(1))
    fixture.tiles.refreshNetworks(): Unit

    an[IllegalArgumentException] should be thrownBy fixture.tiles.networkOf(lane)
    an[IllegalArgumentException] should be thrownBy fixture.tiles.attachmentsOf(lane)
    an[IllegalArgumentException] should be thrownBy fixture.tiles.foreach(
      entityType = Lane,
      area = TileRectangle(origin = TileCoordinate(x = 0, y = 0), width = 5, height = 5),
      network = NetworkId(1)
    )(_ => ())
    an[IllegalArgumentException] should be thrownBy fixture.tiles.networkOf(elsewhere)
    an[IllegalArgumentException] should be thrownBy fixture.tiles.attachmentsOf(elsewhere)
  }

  it should "search for paths to tiles, to entities and to the best of several entities" in {
    val fixture = Networked()
    (1 to 5).foreach(x => fixture.put(entityType = Lane, x = x, y = 1): Unit)
    val corner = fixture.put(entityType = Stall, x = 4, y = 0)
    val stall = fixture.put(entityType = Stall, x = 2, y = 2)
    val booth = fixture.put(entityType = Booth, x = 5, y = 2)
    (6 to 7).foreach(x => fixture.put(entityType = Lawn, x = x, y = 2): Unit)
    fixture.tiles.refreshNetworks(): Unit
    def street(x: Int): PathSearch.Step = PathSearch.Step(layer = 0, tile = TileCoordinate(x = x, y = 1))
    def ground(x: Int): PathSearch.Step = PathSearch.Step(layer = 1, tile = TileCoordinate(x = x, y = 2))

    fixture.tiles.search(
      layer = Street.name,
      profile = "test.cart",
      from = TileCoordinate(x = 5, y = 1),
      goal = Goal.ToTile(layer = Street.name, tile = TileCoordinate(x = 1, y = 1))
    ) shouldBe PathSearch.Result.Found(target = None, steps = Vector(5, 4, 3, 2, 1).map(street), cost = 1024L, expanded = 2)
    fixture.tiles.search(
      layer = Street.name,
      profile = "test.cart",
      from = TileCoordinate(x = 5, y = 1),
      goal = Goal.ToEntity(stall)
    ) shouldBe PathSearch.Result.Found(target = Some(stall), steps = Vector(5, 4, 3, 2).map(street), cost = 768L, expanded = 2)
    fixture.tiles.search(
      layer = Street.name,
      profile = "test.cart",
      from = TileCoordinate(x = 3, y = 1),
      goal = Goal.BestOf(candidates = Vector(stall, corner), maxCost = 256L)
    ) shouldBe PathSearch.Result.Found(target = Some(corner), steps = Vector(3, 4).map(street), cost = 256L, expanded = 3)
    fixture.tiles.search(
      layer = Street.name,
      profile = "test.cart",
      from = TileCoordinate(x = 3, y = 1),
      goal = Goal.BestOf(candidates = Vector(stall, corner), maxCost = 255L)
    ) shouldBe PathSearch.Result.NotFound(expanded = 1)
    fixture.tiles.search(
      layer = Ground.name,
      profile = "test.strider",
      from = TileCoordinate(x = 5, y = 2),
      goal = Goal.ToEntity(booth)
    ) shouldBe PathSearch.Result.Found(target = Some(booth), steps = Vector(ground(5)), cost = 0L, expanded = 1)
    fixture.tiles.search(
      layer = Ground.name,
      profile = "test.strider",
      from = TileCoordinate(x = 7, y = 2),
      goal = Goal.ToEntity(booth)
    ) shouldBe PathSearch.Result.Found(target = Some(booth), steps = Vector(7, 6, 5).map(ground), cost = 512L, expanded = 2 + 2)
    fixture.tiles.search(
      layer = Ground.name,
      profile = "test.strider",
      from = TileCoordinate(x = 2, y = 2),
      goal = Goal.ToEntity(stall)
    ) shouldBe PathSearch.Result.NotFound(expanded = 1)
  }

  it should "reject searches while network changes are pending, with unknown names, outside of the map or for other spaces" in {
    val fixture = Networked()
    fixture.put(entityType = Lane, x = 1, y = 1): Unit
    val elsewhere = fixture.store.spawn(Stall, SpaceId(1))
    val here = TileCoordinate(x = 1, y = 1)
    def search(
      layer: String = Street.name,
      profile: String = "test.cart",
      from: TileCoordinate = here,
      goal: Goal = Goal.ToTile(layer = Street.name, tile = here)
    ): PathSearch.Result =
      fixture.tiles.search(layer = layer, profile = profile, from = from, goal = goal)

    an[IllegalStateException] should be thrownBy search()
    fixture.tiles.refreshNetworks(): Unit
    search() shouldBe PathSearch.Result.Found(
      target = None,
      steps = Vector(PathSearch.Step(layer = 0, tile = here)),
      cost = 0L,
      expanded = 1
    )
    an[IllegalArgumentException] should be thrownBy search(layer = "test.sky")
    an[IllegalArgumentException] should be thrownBy search(profile = "test.sky")
    an[IllegalArgumentException] should be thrownBy search(goal = Goal.ToTile(layer = "test.sky", tile = here))
    an[IllegalArgumentException] should be thrownBy search(from = TileCoordinate(x = mapSize.width, y = 0))
    an[IllegalArgumentException] should be thrownBy search(from = TileCoordinate(x = 0, y = mapSize.height))
    an[IllegalArgumentException] should be thrownBy search(
      goal = Goal.ToTile(layer = Street.name, tile = TileCoordinate(x = mapSize.width, y = 0))
    )
    an[IllegalArgumentException] should be thrownBy search(goal = Goal.ToEntity(elsewhere))
    an[IllegalArgumentException] should be thrownBy search(goal = Goal.BestOf(candidates = Vector(elsewhere), maxCost = 10L))
  }

  it should "declare hubs of entities that attach to the layer, for profiles that use it without transitions" in {
    val fixture = Networked()
    (1 to 5).foreach(x => fixture.put(entityType = Lane, x = x, y = 1): Unit)
    val stall = fixture.put(entityType = Stall, x = 4, y = 0)
    val gone = fixture.put(entityType = Stall, x = 2, y = 0)
    val lawn = fixture.put(entityType = Lawn, x = 7, y = 2)
    val elsewhere = fixture.store.spawn(Stall, SpaceId(1))
    fixture.tiles.remove(gone)
    fixture.store.despawn(gone)
    fixture.tiles.refreshNetworks(): Unit
    def hub(
      entity: EntityId = stall,
      layer: String = Street.name,
      profile: String = Cart.name,
      direction: Hub.Direction = Hub.Direction.To
    ): Hub =
      Hub(entity = entity, layer = layer, profile = profile, direction = direction)

    fixture.tiles.declareHub(hub(direction = Hub.Direction.From))
    fixture.tiles.declareHub(hub())
    fixture.tiles.declareHub(hub())
    fixture.tiles.declareHub(hub(profile = Strider.name))
    fixture.tiles.movementState.map(_.hubs) shouldBe Some(
      Vector(hub(), hub(direction = Hub.Direction.From), hub(profile = Strider.name))
    )

    Vector(
      hub(layer = "test.sky"),
      hub(profile = "test.sky"),
      hub(entity = lawn),
      hub(layer = Ground.name, profile = Strider.name),
      hub(entity = elsewhere),
      hub(entity = gone),
      hub(profile = Wader.name),
      hub(profile = Climber.name)
    ).foreach { rejected =>
      an[IllegalArgumentException] should be thrownBy fixture.tiles.declareHub(rejected)
    }
    the[IllegalArgumentException] thrownBy fixture.tiles.declareHub(hub(entity = lawn)) should have message
      s"requirement failed: Hub entity [${lawn.value}] is not an entity alive in space [0] that attaches to movement layer [${Street.name}]"
    the[IllegalArgumentException] thrownBy fixture.tiles.declareHub(hub(profile = Climber.name)) should have message
      s"requirement failed: Cost profile [${Climber.name}] must use movement layer [${Street.name}] without transitions to route through hubs on it"

    fixture.tiles.removeHub(hub(direction = Hub.Direction.From))
    fixture.tiles.removeHub(hub(direction = Hub.Direction.From))
    fixture.tiles.removeHub(hub(entity = elsewhere))
    an[IllegalArgumentException] should be thrownBy fixture.tiles.removeHub(hub(profile = "test.sky"))
    fixture.tiles.movementState.map(_.hubs) shouldBe Some(Vector(hub(), hub(profile = Strider.name)))
    fixture.tiles.remove(stall)
    fixture.store.despawn(stall)
    fixture.tiles.movementState.map(_.hubs) shouldBe Some(Vector.empty)
  }

  it should "keep hub trees until their component, a height on it or their hub changes" in {
    val fixture = Networked()
    (1 to 5).foreach(x => fixture.put(entityType = Lane, x = x, y = 1): Unit)
    (10 to 14).foreach(x => fixture.put(entityType = Lane, x = x, y = 1): Unit)
    val west = fixture.put(entityType = Stall, x = 3, y = 0)
    val east = fixture.put(entityType = Stall, x = 12, y = 0)
    val first = fixture.walker(x = 1, y = 1)
    val second = fixture.walker(x = 14, y = 1)
    fixture.tiles.refreshNetworks(): Unit
    Vector(west, east).foreach { stall =>
      fixture.tiles.declareHub(Hub(entity = stall, layer = Street.name, profile = Cart.name, direction = Hub.Direction.To))
    }
    def keyOf(stall: EntityId): (Hubs.Key, Int) =
      (Hubs.Key(entity = stall, layer = 0, profile = 0, direction = Hub.Direction.To), Hubs.AllRoots)
    def serve(walker: EntityId, stall: EntityId): Assertion = {
      fixture.tiles.route(walker = walker, goal = Goal.ToEntity(stall), priority = 0, shared = false, tick = Tick(1L))
      fixture.tiles.servePaths(budget = 100) shouldBe Vector(walker)
      fixture.tiles.targetOf(walker) shouldBe stall
    }

    serve(walker = first, stall = west)
    serve(walker = second, stall = east)
    fixture.tiles.movementState.map(_.entries.map(_.path.size)) shouldBe Some(Vector(3, 3))
    fixture.tiles.hubTrees shouldBe Vector(keyOf(west), keyOf(east))

    fixture.put(entityType = Lane, x = 6, y = 1): Unit
    fixture.tiles.hubTrees shouldBe Vector(keyOf(west), keyOf(east))
    fixture.tiles.refreshNetworks(): Unit
    fixture.tiles.hubTrees shouldBe Vector(keyOf(east))
    serve(walker = first, stall = west)
    fixture.tiles.hubTrees shouldBe Vector(keyOf(west), keyOf(east))

    fixture.tiles.setHeight(TileCoordinate(x = 11, y = 1), 0)
    fixture.tiles.setHeight(TileCoordinate(x = 8, y = 5), 3)
    fixture.tiles.hubTrees shouldBe Vector(keyOf(west), keyOf(east))
    fixture.tiles.setHeight(TileCoordinate(x = 11, y = 1), 1)
    fixture.tiles.hubTrees shouldBe Vector(keyOf(west))

    fixture.tiles.remove(west)
    fixture.store.despawn(west)
    fixture.tiles.refreshNetworks(): Unit
    fixture.tiles.hubTrees shouldBe Vector.empty
    fixture.tiles.movementState.map(_.hubs) shouldBe Some(
      Vector(Hub(entity = east, layer = Street.name, profile = Cart.name, direction = Hub.Direction.To))
    )
  }

  it should "restore hubs without their trees and reject invalid or unordered hubs" in {
    val fixture = Networked()
    (1 to 5).foreach(x => fixture.put(entityType = Lane, x = x, y = 1): Unit)
    val west = fixture.put(entityType = Stall, x = 2, y = 0)
    val east = fixture.put(entityType = Stall, x = 4, y = 0)
    val walker = fixture.walker(x = 1, y = 1)
    fixture.tiles.refreshNetworks(): Unit
    val hubs = Vector(west, east).map { stall =>
      Hub(entity = stall, layer = Street.name, profile = Cart.name, direction = Hub.Direction.To)
    }
    hubs.foreach(fixture.tiles.declareHub)
    fixture.tiles.route(walker = walker, goal = Goal.ToEntity(east), priority = 0, shared = false, tick = Tick(1L))
    fixture.tiles.servePaths(budget = 100): Unit
    val state = fixture.tiles.movementState.getOrElse(fail("No movement state"))
    def restored(edited: Vector[Hub]): Option[SimulationState.SpaceMovement] = Some(state.copy(hubs = edited))

    fixture.tiles.hubTrees.size shouldBe 1
    fixture.tiles.restoreMovement(Some(state), Tick(2L))
    fixture.tiles.hubTrees shouldBe Vector.empty
    fixture.tiles.movementState shouldBe Some(state)

    an[IllegalArgumentException] should be thrownBy fixture.tiles.restoreMovement(restored(hubs.reverse), Tick(2L))
    an[IllegalArgumentException] should be thrownBy fixture.tiles.restoreMovement(restored(hubs :+ hubs.head), Tick(2L))
    an[IllegalArgumentException] should be thrownBy fixture.tiles.restoreMovement(
      restored(hubs :+ hubs.head.copy(profile = "test.sky")),
      Tick(2L)
    )
    fixture.tiles.restoreMovement(restored(hubs.take(1)), Tick(2L))
    fixture.tiles.movementState.map(_.hubs) shouldBe Some(hubs.take(1))
  }

  it should "share routes to tiles of the grid layer a walker stands on, at one lookup each, while walkers follow them" in {
    val fixture = Networked()
    (1 to 6).foreach(x => fixture.put(entityType = Lawn, x = x, y = 5): Unit)
    (1 to 3).foreach(x => fixture.put(entityType = Lane, x = x, y = 1): Unit)
    val lawn = fixture.put(entityType = Lawn, x = 9, y = 9)
    fixture.tiles.refreshNetworks(): Unit
    val first = fixture.rambler(x = 1, y = 5)
    val second = fixture.rambler(x = 2, y = 5)
    val third = fixture.rambler(x = 6, y = 5)
    val stuck = fixture.rambler(x = 9, y = 5)
    val trolley = fixture.walker(x = 1, y = 1)
    val goal = Goal.ToTile(layer = Ground.name, tile = TileCoordinate(x = 6, y = 5))
    val street = Goal.ToTile(layer = Street.name, tile = TileCoordinate(x = 3, y = 1))
    def ground(x: Int): Int = mapSize.width * mapSize.height + 5 * mapSize.width + x
    def check(walker: EntityId, target: Goal): Unit = fixture.tiles.checkRoute(walker = walker, goal = target, shared = true)
    def entries: Option[Vector[(MovementStatus, Vector[Int], Vector[(Int, Long)])]] =
      fixture.tiles.movementState.map(_.entries.map(entry => (entry.status, entry.path, entry.versions)))

    check(walker = first, target = goal)
    fixture.tiles.checkRoute(walker = trolley, goal = goal, shared = false)
    the[IllegalArgumentException] thrownBy check(walker = trolley, target = goal) should have message
      s"requirement failed: Walker [${trolley.value}] can only share routes to tiles of the grid layer it stands on but [$goal] provided"
    an[IllegalArgumentException] should be thrownBy check(walker = trolley, target = street)
    an[IllegalArgumentException] should be thrownBy check(walker = first, target = street)
    an[IllegalArgumentException] should be thrownBy check(walker = first, target = Goal.ToEntity(lawn))

    Vector(first, second, third, stuck).foreach { walker =>
      fixture.tiles.route(walker = walker, goal = goal, priority = 0, shared = true, tick = Tick(1L))
    }
    fixture.tiles.servePaths(budget = 3) shouldBe Vector(first, second, third)
    entries shouldBe Some(
      Vector(
        (MovementStatus.Moving, Vector(ground(1), ground(2)), Vector(12 -> 7L)),
        (MovementStatus.Moving, Vector(ground(2), ground(3)), Vector(12 -> 7L)),
        (MovementStatus.Arrived, Vector.empty, Vector.empty),
        (MovementStatus.Waiting, Vector.empty, Vector.empty),
        (MovementStatus.Idle, Vector.empty, Vector.empty)
      )
    )
    fixture.tiles.flowFieldKeys shouldBe Vector(FlowFields.Key(layer = 1, profile = 2, goal = goal.tile))
    fixture.tiles.servePaths(budget = 3) shouldBe Vector(stuck)
    fixture.tiles.statusOf(stuck) shouldBe MovementStatus.Failed
    fixture.tiles.flowFieldKeys shouldBe Vector(FlowFields.Key(layer = 1, profile = 2, goal = goal.tile))

    (2 to 3).foreach(tick => fixture.tiles.advance(Tick(tick.toLong)): Unit)
    entries.map(_.take(2)) shouldBe Some(
      Vector(
        (MovementStatus.Moving, Vector(ground(3), ground(4)), Vector(12 -> 7L)),
        (MovementStatus.Moving, Vector(ground(4), ground(5)), Vector(12 -> 7L))
      )
    )
    (4 to 6).foreach(tick => fixture.tiles.advance(Tick(tick.toLong)): Unit)
    Vector(first, second).map(fixture.tiles.locationOf) shouldBe Vector.fill(2)(Location(layer = Ground.name, tile = goal.tile))
    Vector(first, second).map(fixture.tiles.statusOf) shouldBe Vector.fill(2)(MovementStatus.Arrived)
    fixture.tiles.servePaths(budget = 3) shouldBe Vector.empty
    fixture.tiles.flowFieldKeys shouldBe Vector.empty
  }

  it should "drop flow fields when a chunk they read or a neighbouring chunk changes, and restore shared entries without fields" in {
    val fixture = Networked()
    (1 to 6).foreach(x => fixture.put(entityType = Lawn, x = x, y = 5): Unit)
    (1 to 3).foreach(x => fixture.put(entityType = Lane, x = x, y = 1): Unit)
    fixture.tiles.refreshNetworks(): Unit
    val rambler = fixture.rambler(x = 1, y = 5)
    val trolley = fixture.walker(x = 1, y = 1)
    val goal = Goal.ToTile(layer = Ground.name, tile = TileCoordinate(x = 6, y = 5))
    val key = Vector(FlowFields.Key(layer = 1, profile = 2, goal = goal.tile))
    fixture.tiles.route(walker = rambler, goal = goal, priority = 0, shared = true, tick = Tick(1L))
    fixture.tiles.servePaths(budget = 1): Unit

    fixture.tiles.flowFieldKeys shouldBe key
    fixture.tiles.setHeight(TileCoordinate(x = 40, y = 30), 2)
    fixture.put(entityType = Lane, x = 20, y = 1): Unit
    fixture.tiles.refreshNetworks(): Unit
    fixture.tiles.flowFieldKeys shouldBe key
    fixture.put(entityType = Lawn, x = 20, y = 9): Unit
    fixture.tiles.flowFieldKeys shouldBe Vector.empty
    fixture.tiles.advance(Tick(2L)): Unit
    fixture.tiles.flowFieldKeys shouldBe key
    fixture.tiles.setHeight(TileCoordinate(x = 3, y = 20), 1)
    fixture.tiles.flowFieldKeys shouldBe Vector.empty
    fixture.tiles.advance(Tick(3L)): Unit
    fixture.tiles.flowFieldKeys shouldBe key

    val state = fixture.tiles.movementState.getOrElse(fail("No movement state"))
    def restore(walker: EntityId)(edit: SimulationState.MovementEntry => SimulationState.MovementEntry): Unit =
      fixture.tiles.restoreMovement(
        Some(state.copy(entries = state.entries.map(entry => if (entry.entity == walker) edit(entry) else entry))),
        Tick(4L)
      )
    val longer = state.entries.head.path :+ (state.entries.head.path.last + 1)

    fixture.tiles.restoreMovement(Some(state), Tick(4L))
    fixture.tiles.flowFieldKeys shouldBe Vector.empty
    fixture.tiles.movementState shouldBe Some(state)
    the[IllegalArgumentException] thrownBy restore(rambler)(
      _.copy(goal = Some(Goal.ToEntity(rambler)), target = rambler)
    ) should have message
      s"requirement failed: Movement entry of entity [${rambler.value}] shares a route that is not to a tile of the grid layer it stands on"
    an[IllegalArgumentException] should be thrownBy restore(trolley)(
      _.copy(status = MovementStatus.Waiting, goal = Some(goal), shared = true)
    )
    an[IllegalArgumentException] should be thrownBy restore(trolley)(_.copy(shared = true))
    an[IllegalArgumentException] should be thrownBy restore(rambler)(_.copy(path = longer))
    restore(rambler)(_.copy(path = longer, shared = false))
    fixture.tiles.movementState.map(_.entries.head.path) shouldBe Some(longer)
  }

  it should "keep exactly the flow fields that waiting or moving walkers share, whatever happens to the walkers" in {
    val fixture = Networked()
    val random = Random(5L)
    for {
      x <- 1 to 12
      y <- 2 to 7
    } fixture.put(entityType = Lawn, x = x, y = y): Unit
    fixture.tiles.refreshNetworks(): Unit
    val goals = Vector((12, 2), (1, 7), (6, 4), (9, 6)).map { (x, y) =>
      Goal.ToTile(layer = Ground.name, tile = TileCoordinate(x = x, y = y))
    }
    def keyOf(entry: SimulationState.MovementEntry): Option[FlowFields.Key] =
      entry.goal.collect { case Goal.ToTile(_, tile) if entry.shared => FlowFields.Key(layer = 1, profile = 2, goal = tile) }
    def entries: Vector[SimulationState.MovementEntry] =
      fixture.tiles.movementState.toVector.flatMap(_.entries)
    val walkers = mutable.ArrayBuffer.empty[EntityId]
    var kept = 0
    var dropped = 0

    (1 to 150).foreach { tick =>
      if (walkers.size < 10 && random.nextInt(3) == 0) {
        walkers += fixture.rambler(x = 1 + random.nextInt(12), y = 2 + random.nextInt(6))
      }
      if (walkers.nonEmpty && random.nextInt(2) == 0) {
        fixture.tiles.route(
          walker = walkers(random.nextInt(walkers.size)),
          goal = goals(random.nextInt(goals.size)),
          priority = random.nextInt(2),
          shared = random.nextInt(4) != 0,
          tick = Tick(tick.toLong)
        )
      }
      if (walkers.nonEmpty && random.nextInt(12) == 0) {
        val removed = walkers.remove(random.nextInt(walkers.size))
        fixture.tiles.removeWalker(removed)
        fixture.store.despawn(removed)
      }
      if (random.nextInt(20) == 0) fixture.tiles.restoreMovement(fixture.tiles.movementState, Tick(tick.toLong))

      val before = fixture.tiles.flowFieldKeys
      val waiting = entries
      val served = fixture.tiles.servePaths(budget = 1 + random.nextInt(4))
      val used = entries
        .filter(entry => entry.status == MovementStatus.Waiting || entry.status == MovementStatus.Moving)
        .flatMap(keyOf)
      val opened = (before ++ waiting.filter(entry => served.contains(entry.entity)).flatMap(keyOf)).distinct.sorted
      withClue(s"tick [$tick]: ") {
        fixture.tiles.flowFieldKeys shouldBe opened.filter(used.contains)
      }
      kept += opened.count(used.contains)
      dropped += opened.count(key => !used.contains(key))
      fixture.tiles.advance(Tick(tick.toLong)): Unit
    }

    kept should be > 50
    dropped should be > 5
  }

  it should "start roams on the network layer a walker stands on and judge roamers by what their roaming lets them walk" in {
    val fixture = Networked()
    Vector(2, 4, 9).foreach(x => fixture.put(entityType = Lane, x = x, y = 1): Unit)
    val middle = fixture.put(entityType = Lane, x = 3, y = 1)
    val home = fixture.put(entityType = Stall, x = 3, y = 0)
    fixture.tiles.refreshNetworks(): Unit
    def located(x: Int): EntityId = {
      val id = fixture.store.spawn(Rambler, SpaceId(0))
      fixture.tiles.locate(entity = id, layer = Street.name, tile = TileCoordinate(x = x, y = 1))
      id
    }
    val roamer = located(x = 3)
    val stranded = located(x = 9)
    val grounded = fixture.rambler(x = 3, y = 5)
    val roaming = Roaming(
      layer = Street.name,
      shortDistance = 2,
      longDistance = 2,
      longWalk = Roaming.LongWalk.Every(1),
      directions = Vector(Roaming.Direction.North, Roaming.Direction.East),
      junctionChoice = Roaming.JunctionChoice.Uniform,
      extraWalkable = Vector("road")
    )
    def check(walker: EntityId, edited: Roaming): Unit = fixture.tiles.checkRoam(walker = walker, roaming = edited, home = home)
    def street(x: Int): Int = mapSize.width + x
    def ground(x: Int): Int = mapSize.width * mapSize.height + mapSize.width + x

    check(walker = roamer, edited = roaming)
    the[IllegalArgumentException] thrownBy check(walker = grounded, edited = roaming) should have message
      s"requirement failed: Walker [${grounded.value}] can only roam on the network layer it stands on but [${Street.name}] provided"
    an[IllegalArgumentException] should be thrownBy check(walker = grounded, edited = roaming.copy(layer = Ground.name))
    an[IllegalArgumentException] should be thrownBy check(walker = roamer, edited = roaming.copy(layer = "test.unknown"))
    an[IllegalArgumentException] should be thrownBy check(walker = roamer, edited = roaming.copy(blockedBy = Vector("gate")))
    an[IllegalArgumentException] should be thrownBy check(walker = roamer, edited = roaming.copy(extraWalkable = Vector("gate")))
    an[IllegalArgumentException] should be thrownBy fixture.tiles.checkRoam(
      walker = roamer,
      roaming = roaming,
      home = EntityId.Empty
    )
    an[IllegalArgumentException] should be thrownBy fixture.tiles.checkRoam(walker = home, roaming = roaming, home = home)

    fixture.tiles.roam(walker = stranded, roaming = roaming, home = home, priority = 2, tick = Tick(1L)) shouldBe true
    fixture.tiles.roam(walker = roamer, roaming = roaming, home = home, priority = 2, tick = Tick(1L)) shouldBe false
    val roam = SimulationState.Roam(remaining = 2, choice = Roaming.JunctionChoice.Uniform, blocked = 0, extra = 2)
    fixture.tiles.movementState.map(
      _.entries.map(entry => (entry.status, entry.goal, entry.priority, entry.path, entry.walks, entry.roam))
    ) shouldBe Some(
      Vector(
        (MovementStatus.Roaming, Some(Goal.ToEntity(home)), 2, Vector(street(3), street(4)), 1, Some(roam)),
        (MovementStatus.Failed, Some(Goal.ToEntity(home)), 2, Vector.empty, 1, None),
        (MovementStatus.Idle, None, 0, Vector.empty, 0, None)
      )
    )

    val state = fixture.tiles.movementState.getOrElse(fail("No movement state"))
    def restore(edit: SimulationState.MovementEntry => SimulationState.MovementEntry): Unit =
      fixture.tiles.restoreMovement(
        Some(state.copy(entries = state.entries.map(entry => if (entry.entity == roamer) edit(entry) else entry))),
        Tick(2L)
      )
    val invalid: Vector[SimulationState.MovementEntry => SimulationState.MovementEntry] = Vector(
      _.copy(status = MovementStatus.Moving),
      _.copy(walks = -1),
      _.copy(goal = Some(Goal.ToTile(layer = Street.name, tile = TileCoordinate(x = 4, y = 1)))),
      _.copy(roam = Some(roam.copy(remaining = 0))),
      _.copy(roam = Some(roam.copy(blocked = 1))),
      _.copy(roam = Some(roam.copy(extra = 4))),
      _.copy(roam = Some(roam.copy(blocked = 2))),
      _.copy(path = Vector(street(3), street(4), street(5))),
      _.copy(location = ground(3), path = Vector(ground(3), ground(4)))
    )

    the[IllegalArgumentException] thrownBy restore(_.copy(roam = None)) should have message
      s"requirement failed: Movement entry of entity [${roamer.value}] with status [Roaming] has an invalid roaming state"
    invalid.foreach(edit => an[IllegalArgumentException] should be thrownBy restore(edit))
    restore(_.copy(progress = 255, walks = 0, roam = Some(roam.copy(remaining = 1))))
    fixture.tiles.movementState.map(_.entries.head) shouldBe
      Some(state.entries.head.copy(progress = 255, walks = 0, roam = Some(roam.copy(remaining = 1))))
    restore(identity)
    fixture.tiles.movementState shouldBe Some(state)

    fixture.tiles.remove(middle)
    val replaced = fixture.put(entityType = Lane, x = 3, y = 1)
    fixture.tiles.refreshWalkers() shouldBe Vector.empty
    fixture.tiles.statusOf(roamer) shouldBe MovementStatus.Roaming
    fixture.tiles.remove(replaced)
    fixture.tiles.refreshWalkers() shouldBe Vector(roamer)
    (fixture.tiles.statusOf(roamer), fixture.tiles.movementState.map(_.entries.head.roam)) shouldBe
      (MovementStatus.RoadLost, Some(None))
  }

  it should "wake step-waking walkers that entered tiles and stamp the maximum around the tiles entered this tick or stood on" in {
    val fixture = Networked(layers = Marks.registry, ground = Ground.copy(terrain = Some(Marks.soil)))
    (1 to 6).foreach(x => fixture.put(entityType = Lawn, x = x, y = 5): Unit)
    (1 to 3).foreach(x => fixture.put(entityType = Lane, x = x, y = 1): Unit)
    fixture.tiles.refreshNetworks(): Unit
    val crier = fixture.crier(x = 1, y = 5)
    val rambler = fixture.rambler(x = 1, y = 5)
    val trolley = fixture.walker(x = 1, y = 1)
    val idle = fixture.rambler(x = 6, y = 5)
    def tile(x: Int, y: Int): TileCoordinate = TileCoordinate(x = x, y = y)
    def box(xs: Range, ys: Range): Vector[TileCoordinate] = ys.toVector.flatMap(y => xs.map(x => tile(x = x, y = y)))
    def area(walker: EntityId, range: Int): Vector[TileCoordinate] =
      fixture.tiles.checkStamp(walker = walker, layer = Marks.heat, range = range)
    def heard: Vector[Long] = Vector(tile(x = 1, y = 1), tile(x = 2, y = 1), tile(x = 20, y = 30)).map { found =>
      fixture.tiles.mapStore.get(Marks.heard, found).value
    }

    area(walker = crier, range = 1) shouldBe box(xs = 0 to 2, ys = 4 to 6)
    Vector(crier, rambler).foreach { walker =>
      fixture.tiles.route(
        walker = walker,
        goal = Goal.ToTile(layer = Ground.name, tile = tile(x = 6, y = 5)),
        priority = 0,
        shared = false,
        tick = Tick(1L)
      )
    }
    fixture.tiles.route(
      walker = trolley,
      goal = Goal.ToTile(layer = Street.name, tile = tile(x = 3, y = 1)),
      priority = 0,
      shared = false,
      tick = Tick(1L)
    )
    fixture.tiles.servePaths(budget = 100) shouldBe Vector(crier, rambler, trolley)

    fixture.tiles.advance(Tick(2L)) shouldBe (3, Vector(crier))
    area(walker = crier, range = 0) shouldBe Vector(tile(x = 2, y = 5), tile(x = 3, y = 5))
    area(walker = crier, range = 1) shouldBe box(xs = 1 to 3, ys = 4 to 6) ++ box(xs = 4 to 4, ys = 4 to 6)
    area(walker = rambler, range = 0) shouldBe Vector(tile(x = 2, y = 5))
    area(walker = trolley, range = 1) shouldBe box(xs = 0 to 2, ys = 0 to 2)
    area(walker = idle, range = 0) shouldBe Vector(tile(x = 6, y = 5))
    area(walker = idle, range = Int.MaxValue) shouldBe box(xs = 0 until mapSize.width, ys = 0 until mapSize.height)
    fixture.tiles.advance(Tick(3L)) shouldBe (3, Vector(crier))
    area(walker = crier, range = 0) shouldBe Vector(tile(x = 4, y = 5), tile(x = 5, y = 5))
    fixture.tiles.advance(Tick(4L)) shouldBe (3, Vector(crier))
    fixture.tiles.statusOf(crier) shouldBe MovementStatus.Arrived
    area(walker = crier, range = 0) shouldBe Vector(tile(x = 6, y = 5))
    fixture.tiles.advance(Tick(5L)) shouldBe (2, Vector.empty)
    area(walker = trolley, range = 0) shouldBe Vector(tile(x = 2, y = 1))
    area(walker = rambler, range = 0) shouldBe Vector(tile(x = 5, y = 5))

    val marked = Vector(tile(x = 1, y = 1), tile(x = 2, y = 1), tile(x = 20, y = 30))
    val far = mapSize.chunkIndex(marked(2))
    val versions = fixture.tiles.mapStore.state.versions
    fixture.tiles.stamp(layer = Marks.heat, tiles = marked, value = 5)
    fixture.tiles.stamp(layer = Marks.heat, tiles = marked.take(1), value = 3)
    fixture.tiles.stamp(layer = Marks.heat, tiles = marked.take(1), value = 5)
    fixture.tiles.stamp(layer = Marks.heat, tiles = marked.drop(2), value = 8)
    fixture.tiles.stamp(layer = Marks.tally, tiles = marked.take(2), value = 1L << 40)
    fixture.tiles.stamp(layer = Marks.tally, tiles = marked.take(1), value = 7L)
    fixture.tiles.stamp(layer = Marks.heard, tiles = marked.drop(1), value = Tick(9L))
    fixture.tiles.stamp(layer = Marks.heard, tiles = marked.drop(1), value = Tick(4L))

    marked.map(found => fixture.tiles.mapStore.get(Marks.heat, found)) shouldBe Vector(5, 5, 8)
    marked.map(found => fixture.tiles.mapStore.get(Marks.tally, found)) shouldBe Vector(1L << 40, 1L << 40, 0L)
    heard shouldBe Vector(0L, 9L, 9L)
    far should not be 0
    fixture.tiles.mapStore.state.versions shouldBe versions.updated(0, versions(0) + 5L).updated(far, versions(far) + 3L)

    val lane = fixture.put(entityType = Lane, x = 10, y = 10)
    the[IllegalArgumentException] thrownBy area(walker = lane, range = 0) should have message
      s"Entity [${lane.value}] does not move"
    the[IllegalArgumentException] thrownBy area(walker = crier, range = -1) should have message
      s"requirement failed: Walker [${crier.value}] must stamp within a range of at least 0 but [-1] provided"
    the[IllegalArgumentException] thrownBy fixture.tiles.checkStamp(walker = crier, layer = TestLayers.count, range = 0) should
      have message "requirement failed: Tile layer [test.count] is not registered"
    the[IllegalArgumentException] thrownBy fixture.tiles.checkStamp(walker = crier, layer = Marks.soil, range = 0) should
      have message "requirement failed: Tile layer [test.soil] holds movement classes, so it cannot be stamped"
    fixture.tiles.checkStamp(walker = crier, layer = Marks.heard, range = 0) shouldBe Vector(tile(x = 6, y = 5))
  }

  it should "move occupying walkers only toward tiles granted to them, one tile per tick, and block them at their limit" in {
    val fixture = Networked()
    (1 to 6).foreach(x => fixture.put(entityType = Lawn, x = x, y = 5): Unit)
    val porter = fixture.porter(x = 1, y = 5)
    val passer = fixture.rambler(x = 2, y = 5)
    val sitter = fixture.porter(x = 3, y = 5)
    def tile(x: Int): TileCoordinate = TileCoordinate(x = x, y = 5)
    Vector(porter, passer).foreach { walker =>
      fixture.tiles.route(
        walker = walker,
        goal = Goal.ToTile(layer = Ground.name, tile = tile(6)),
        priority = 0,
        shared = false,
        tick = Tick(1L)
      )
    }
    fixture.tiles.servePaths(budget = 100) shouldBe Vector(porter, passer)

    fixture.tiles.advance(Tick(2L)) shouldBe (2, Vector.empty)
    (fixture.tiles.locationOf(porter).tile, fixture.tiles.segmentOf(porter)) shouldBe (tile(1), None)
    fixture.tiles.segmentOf(passer).map(_.to.tile) shouldBe Some(tile(4))
    fixture.tiles.claim() shouldBe Vector.empty
    fixture.entryOf(porter).held shouldBe true
    fixture.tiles.segmentOf(porter).map(_.to.tile) shouldBe Some(tile(2))

    fixture.tiles.advance(Tick(3L)) shouldBe (2, Vector.empty)
    val entered = fixture.entryOf(porter)
    (fixture.tiles.locationOf(porter).tile, entered.progress, entered.held) shouldBe (tile(2), 0, false)
    fixture.tiles.segmentOf(porter) shouldBe None
    val state = fixture.tiles.movementState.getOrElse(fail("No movement state"))

    fixture.tiles.claim() shouldBe Vector.empty
    fixture.entryOf(porter).denied shouldBe 1
    fixture.tiles.advance(Tick(4L)) shouldBe (2, Vector.empty)
    fixture.tiles.locationOf(porter).tile shouldBe tile(2)
    fixture.tiles.claim() shouldBe Vector(porter)
    val blocked = fixture.entryOf(porter)
    (blocked.status, blocked.goal, blocked.path, blocked.held, blocked.denied) shouldBe
      (MovementStatus.Blocked, Some(Goal.ToTile(layer = Ground.name, tile = tile(6))), Vector.empty, false, 0)
    fixture.tiles.locationOf(sitter).tile shouldBe tile(3)

    def restore(walker: EntityId)(edit: SimulationState.MovementEntry => SimulationState.MovementEntry): Unit =
      fixture.tiles.restoreMovement(
        Some(state.copy(entries = state.entries.map(entry => if (entry.entity == walker) edit(entry) else entry))),
        Tick(4L)
      )
    val invalid: Vector[(EntityId, SimulationState.MovementEntry => SimulationState.MovementEntry)] = Vector(
      porter -> (_.copy(denied = -1)),
      porter -> (_.copy(held = true, denied = 1)),
      porter -> (_.copy(denied = 2)),
      porter -> (_.copy(progress = 100)),
      sitter -> (_.copy(held = true)),
      sitter -> (_.copy(denied = 1)),
      passer -> (_.copy(held = true)),
      passer -> (_.copy(denied = 1))
    )

    the[IllegalArgumentException] thrownBy restore(porter)(_.copy(denied = 2)) should have message
      s"requirement failed: Movement entry of entity [${porter.value}] with status [Moving] has an invalid claim"
    invalid.foreach((walker, edit) => an[IllegalArgumentException] should be thrownBy restore(walker)(edit))
    restore(porter)(_.copy(denied = 1))
    fixture.entryOf(porter).denied shouldBe 1
    restore(porter)(_.copy(held = true, progress = 100))
    fixture.entryOf(porter).progress shouldBe 100
    restore(porter)(identity)
    fixture.tiles.movementState shouldBe Some(state)
  }

  it should "restore occupying walkers that share a tile or stand on a held one, but not two that hold the same tile" in {
    val fixture = Networked()
    (1 to 6).foreach(x => fixture.put(entityType = Lawn, x = x, y = 5): Unit)
    val porter = fixture.porter(x = 1, y = 5)
    val sitter = fixture.porter(x = 4, y = 5)
    def tile(x: Int): TileCoordinate = TileCoordinate(x = x, y = 5)
    fixture.tiles.route(
      walker = porter,
      goal = Goal.ToTile(layer = Ground.name, tile = tile(6)),
      priority = 0,
      shared = false,
      tick = Tick(1L)
    )
    fixture.tiles.servePaths(budget = 100) shouldBe Vector(porter)
    fixture.tiles.advance(Tick(2L)) shouldBe (1, Vector.empty)
    fixture.tiles.claim() shouldBe Vector.empty
    val state = fixture.tiles.movementState.getOrElse(fail("No movement state"))
    val holding = fixture.entryOf(porter)
    def restore(edit: SimulationState.MovementEntry => SimulationState.MovementEntry): Unit =
      fixture.tiles.restoreMovement(
        Some(state.copy(entries = state.entries.map(entry => if (entry.entity == sitter) edit(entry) else entry))),
        Tick(2L)
      )

    holding.held shouldBe true
    restore(_ => holding.copy(entity = sitter, held = false))
    fixture.tiles.locationOf(sitter) shouldBe fixture.tiles.locationOf(porter)
    restore(_.copy(location = holding.path(holding.step + 1)))
    fixture.tiles.locationOf(sitter).tile shouldBe tile(2)
    the[IllegalArgumentException] thrownBy restore(_ => holding.copy(entity = sitter)) should have message
      "requirement failed: Movement entries of space [0] must not hold a tile more than once"
    restore(identity)
    fixture.tiles.movementState shouldBe Some(state)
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
    val movement: MovementRegistry = MovementRegistry(
      movementLayers = Seq.empty,
      costProfiles = Seq.empty,
      moduleTransitions = Seq.empty,
      tileLayers = LayerRegistry(Seq.empty),
      registry = registry
    )
    val tiles: SpaceTiles =
      SpaceTiles(
        mapStore = mapStore,
        store = store,
        registry = registry,
        effects = effects,
        movement = movement,
        space = SpaceId(0),
        seed = 0L
      )
  }

  object Stray
      extends TestPlaceables.Idle(
        typeName = "test.stray",
        typePhase = Phase.Terrain,
        typePlacement = Some(Placement(Vector(Placement.Variant(Footprint.rectangle(width = 1, height = 1)))))
      )

  val Street: MovementLayer = MovementLayer(name = "test.street", kind = MovementLayer.Kind.Network, classes = Vector("road"))
  val Ground: MovementLayer = MovementLayer(name = "test.ground", kind = MovementLayer.Kind.Grid, classes = Vector("grass"))

  val Cart: CostProfile =
    CostProfile(
      name = "test.cart",
      layers = Vector(CostProfile.Layer(layer = Street.name, weights = Vector(CostProfile.Weight("road", 1))))
    )
  val Strider: CostProfile = CostProfile(
    name = "test.strider",
    layers = Vector(
      CostProfile.Layer(layer = Street.name, weights = Vector(CostProfile.Weight("road", 1))),
      CostProfile.Layer(layer = Ground.name, weights = Vector(CostProfile.Weight("grass", 1)))
    )
  )

  object Lane
      extends TestPlaceables.Idle(
        typeName = "test.lane",
        typePhase = Phase.Terrain,
        typePlacement = Some(
          Placement(
            variants = Vector(Placement.Variant(Footprint.rectangle(width = 1, height = 1))),
            surfaces = Vector(Placement.Surface(Street.name, "road"))
          )
        )
      )

  object Stall
      extends TestPlaceables.Idle(
        typeName = "test.stall",
        typePhase = Phase.Buildings,
        typePlacement = Some(
          Placement(
            variants = Vector(Placement.Variant(Footprint.rectangle(width = 1, height = 1))),
            attachment = Some(Placement.Attachment(layer = Street.name, distance = 1, metric = Distance.Manhattan))
          )
        )
      )

  object Lawn
      extends TestPlaceables.Idle(
        typeName = "test.lawn",
        typePhase = Phase.Terrain,
        typePlacement = Some(
          Placement(
            variants = Vector(Placement.Variant(Footprint.rectangle(width = 1, height = 1))),
            surfaces = Vector(Placement.Surface(Ground.name, "grass"))
          )
        )
      )

  object Booth
      extends TestPlaceables.Idle(
        typeName = "test.booth",
        typePhase = Phase.Buildings,
        typePlacement = Some(
          Placement(
            variants = Vector(Placement.Variant(Footprint.rectangle(width = 1, height = 1))),
            surfaces = Vector(Placement.Surface(Ground.name, "grass")),
            attachment = Some(Placement.Attachment(layer = Street.name, distance = 1, metric = Distance.Manhattan))
          )
        )
      )

  val Steps: Transition = Transition(name = "test.steps", from = Street.name, to = Ground.name, cost = 0)

  val Wader: CostProfile =
    CostProfile(
      name = "test.wader",
      layers = Vector(CostProfile.Layer(layer = Ground.name, weights = Vector(CostProfile.Weight("grass", 1))))
    )
  val Climber: CostProfile = CostProfile(
    name = "test.climber",
    layers = Vector(
      CostProfile.Layer(layer = Street.name, weights = Vector(CostProfile.Weight("road", 1))),
      CostProfile.Layer(layer = Ground.name, weights = Vector(CostProfile.Weight("grass", 1)))
    ),
    transitions = Vector(Steps.name)
  )

  object Trolley
      extends EntityType(
        name = "test.trolley",
        phase = Phase.Walkers,
        movement = Some(Movement(profile = Cart.name, speed = 64))
      ) {
    override def update(context: EntityContext.Update): WakeRequest = WakeRequest.Never
  }

  object Rambler
      extends EntityType(
        name = "test.rambler",
        phase = Phase.Walkers,
        movement = Some(Movement(profile = Wader.name, speed = 256))
      ) {
    override def update(context: EntityContext.Update): WakeRequest = WakeRequest.Never
  }

  object Crier
      extends EntityType(
        name = "test.crier",
        phase = Phase.Walkers,
        movement = Some(Movement(profile = Wader.name, speed = 512, stepWakes = true))
      ) {
    override def update(context: EntityContext.Update): WakeRequest = WakeRequest.Never
  }

  object Porter
      extends EntityType(
        name = "test.porter",
        phase = Phase.Walkers,
        movement = Some(Movement(profile = Wader.name, speed = 384, occupancy = Some(Movement.Occupancy(blockedLimit = 2))))
      ) {
    override def update(context: EntityContext.Update): WakeRequest = WakeRequest.Never
  }

  object Marks extends TileLayers {
    val heat: TileLayer.OfInt = intLayer("test.heat")
    val soil: TileLayer.OfInt = intLayer("test.soil")
    val tally: TileLayer.OfLong = longLayer("test.tally")
    val heard: TileLayer.OfTick = tickLayer("test.heard")

    val registry: LayerRegistry = LayerRegistry(layers)
  }

  final class Networked(layers: LayerRegistry = LayerRegistry(Seq.empty), ground: MovementLayer = Ground) {
    val registry: EntityTypeRegistry = EntityTypeRegistry(Seq(Lane, Stall, Booth, Lawn, Trolley, Rambler, Crier, Porter))
    val store: EntityStore = EntityStore(registry, initialCapacity = 4)
    val tiles: SpaceTiles =
      SpaceTiles(
        mapStore = MapStore(MapContent.flat(mapSize), layers),
        store = store,
        registry = registry,
        effects = EffectRegistry(Seq.empty, registry),
        movement = MovementRegistry(
          movementLayers = Seq(Street, ground),
          costProfiles = Seq(Cart, Strider, Wader, Climber),
          moduleTransitions = Seq(Steps),
          tileLayers = layers,
          registry = registry
        ),
        space = SpaceId(0),
        seed = 0L
      )

    def put(entityType: EntityType, x: Int, y: Int): EntityId =
      tiles.place(
        entityType = entityType,
        origin = TileCoordinate(x = x, y = y),
        orientation = Orientation.Rotated0,
        variant = 0,
        faction = FactionId.Empty
      )

    def walker(x: Int, y: Int): EntityId = {
      val id = store.spawn(Trolley, SpaceId(0))
      tiles.locate(entity = id, layer = Street.name, tile = TileCoordinate(x = x, y = y))
      id
    }

    def rambler(x: Int, y: Int): EntityId = {
      val id = store.spawn(Rambler, SpaceId(0))
      tiles.locate(entity = id, layer = Ground.name, tile = TileCoordinate(x = x, y = y))
      id
    }

    def crier(x: Int, y: Int): EntityId = {
      val id = store.spawn(Crier, SpaceId(0))
      tiles.locate(entity = id, layer = Ground.name, tile = TileCoordinate(x = x, y = y))
      id
    }

    def porter(x: Int, y: Int): EntityId = {
      val id = store.spawn(Porter, SpaceId(0))
      tiles.locate(entity = id, layer = Ground.name, tile = TileCoordinate(x = x, y = y))
      id
    }

    def entryOf(walker: EntityId): SimulationState.MovementEntry =
      tiles.movementState.toVector
        .flatMap(_.entries)
        .find(_.entity == walker)
        .getOrElse(throw IllegalArgumentException("Not found"))
  }
}
