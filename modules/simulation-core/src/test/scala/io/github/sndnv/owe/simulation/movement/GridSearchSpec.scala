package io.github.sndnv.owe.simulation.movement

import io.github.sndnv.owe.api.entity.EntityContext
import io.github.sndnv.owe.api.entity.EntityId
import io.github.sndnv.owe.api.entity.EntityType
import io.github.sndnv.owe.api.entity.Phase
import io.github.sndnv.owe.api.entity.WakeRequest
import io.github.sndnv.owe.api.map.Footprint
import io.github.sndnv.owe.api.map.MapSize
import io.github.sndnv.owe.api.map.TileCoordinate
import io.github.sndnv.owe.api.map.TileLayer
import io.github.sndnv.owe.api.map.TileLayers
import io.github.sndnv.owe.api.map.TileOffset
import io.github.sndnv.owe.api.module.migration.ColumnState
import io.github.sndnv.owe.api.movement.CostProfile
import io.github.sndnv.owe.api.movement.MovementLayer
import io.github.sndnv.owe.api.movement.Transition
import io.github.sndnv.owe.api.placement.Placement
import io.github.sndnv.owe.simulation.map.LayerRegistry
import io.github.sndnv.owe.simulation.map.MapContent
import io.github.sndnv.owe.simulation.map.MapStore
import io.github.sndnv.owe.simulation.store.EntityTypeRegistry
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import scala.collection.mutable
import scala.util.Random

class GridSearchSpec extends AnyFlatSpec with Matchers {
  import GridSearchSpec.Boat
  import GridSearchSpec.Carter
  import GridSearchSpec.Fixture
  import GridSearchSpec.OnLand
  import GridSearchSpec.OnRoad
  import GridSearchSpec.OnWater
  import GridSearchSpec.Walker
  import GridSearchSpec.land
  import GridSearchSpec.street
  import GridSearchSpec.tile
  import GridSearchSpec.to
  import GridSearchSpec.water

  "A PathSearch on grid layers" should "walk straight and diagonally across open ground inside one chunk" in {
    val fixture = Fixture(MapSize(width = 16, height = 16))

    fixture.find(profile = Walker, from = land(0, 0), targets = to(land(5, 3))) match {
      case PathSearch.Result.Found(None, steps, cost, _) =>
        cost shouldBe 1598L
        steps.size shouldBe 6
        steps.head shouldBe land(0, 0)
        steps.last shouldBe land(5, 3)
        fixture.priceOf(profile = Walker, steps = steps) shouldBe Some(cost)
      case other => fail(s"Unexpected result [$other]")
    }
  }

  it should "cross chunk borders on straight lines and apply the maximum cost to the cost through the chunk graph" in {
    val fixture = Fixture(MapSize(width = 32, height = 16))
    val straight =
      PathSearch.Result.Found(target = None, steps = (2 to 29).toVector.map(land(_, 8)), cost = 6912L, expanded = 4 + 27)

    fixture.find(profile = Walker, from = land(2, 8), targets = to(land(29, 8))) shouldBe straight
    fixture.find(profile = Walker, from = land(2, 8), targets = to(land(29, 8)), maxCost = 8396L) shouldBe straight
    fixture.find(profile = Walker, from = land(2, 8), targets = to(land(29, 8)), maxCost = 8395L) match {
      case PathSearch.Result.NotFound(_) => succeed
      case other                         => fail(s"Unexpected result [$other]")
    }
  }

  it should "walk around a wall that spans chunks" in {
    val fixture = Fixture(MapSize(width = 32, height = 16))
    (0 until 14).foreach(y => fixture.paint(layer = OnLand, at = tile(16, y), value = 3))

    fixture.verify(profile = Walker, from = land(10, 2), target = land(22, 2)).map(_.tile.x).max should be > 15
  }

  it should "leave the chunk of its start and goal when the way inside it is blocked" in {
    val open = Fixture(MapSize(width = 16, height = 32))
    val walled = Fixture(MapSize(width = 16, height = 32))
    (0 until 16).foreach(y => walled.paint(layer = OnLand, at = tile(8, y), value = 3))

    open.find(profile = Walker, from = land(2, 8), targets = to(land(12, 8))) match {
      case PathSearch.Result.Found(_, steps, cost, _) =>
        steps shouldBe (2 to 12).toVector.map(land(_, 8))
        cost shouldBe 2560L
      case other => fail(s"Unexpected result [$other]")
    }
    walled.verify(profile = Walker, from = land(2, 8), target = land(12, 8)).exists(_.tile.y >= 16) shouldBe true
  }

  it should "cross water through fords and use roads through stairways" in {
    val river = Fixture(MapSize(width = 32, height = 16))
    (0 until 16).foreach { y =>
      (10 to 12).foreach { x =>
        river.paint(layer = OnLand, at = tile(x, y), value = 0)
        river.paint(layer = OnWater, at = tile(x, y), value = 1)
      }
    }
    river.build(at = tile(9, 8), kind = 'j')
    river.build(at = tile(13, 8), kind = 'j')
    val fixture = Fixture(MapSize(width = 32, height = 16))
    fixture.build(at = tile(3, 4), kind = 's')
    (4 to 27).foreach(x => fixture.build(at = tile(x, 4), kind = 'p'))
    fixture.build(at = tile(28, 4), kind = 's')

    river.verify(profile = Walker, from = land(2, 8), target = land(20, 8)).map(_.layer).distinct shouldBe Vector(OnLand, OnWater)
    river.verify(profile = Boat, from = water(10, 0), target = water(12, 15)).map(_.layer).distinct shouldBe Vector(OnWater)
    fixture.find(profile = Carter, from = land(2, 4), targets = to(land(29, 4))) match {
      case PathSearch.Result.Found(_, steps, cost, _) =>
        steps shouldBe Vector(land(2, 4), land(3, 4)) ++ (3 to 28).toVector.map(street(_, 4)) ++ Vector(land(28, 4), land(29, 4))
        cost shouldBe 7680L
        fixture
          .oracle(hierarchy = false)
          .search(profile = Carter, from = land(2, 4), targets = to(land(29, 4)), maxCost = Long.MaxValue) shouldBe
          Some(cost -> None)
      case other => fail(s"Unexpected result [$other]")
    }
  }

  it should "find nothing for goals enclosed by blocked tiles" in {
    val fixture = Fixture(MapSize(width = 16, height = 16))
    for {
      y <- 7 to 9
      x <- 7 to 9
      if x != 8 || y != 8
    } fixture.paint(layer = OnLand, at = tile(x, y), value = 3)

    fixture.find(profile = Walker, from = land(2, 2), targets = to(land(8, 8))) match {
      case PathSearch.Result.NotFound(_) => succeed
      case other                         => fail(s"Unexpected result [$other]")
    }
  }

  it should "choose the lowest entity among grid goals of equal cost" in {
    val fixture = Fixture(MapSize(width = 16, height = 16))
    val targets = Vector(
      PathSearch.Target(step = land(4, 8), entity = Some(EntityId.fromValue(7L))),
      PathSearch.Target(step = land(12, 8), entity = Some(EntityId.fromValue(3L)))
    )

    fixture.find(profile = Walker, from = land(8, 8), targets = targets) match {
      case PathSearch.Result.Found(target, steps, cost, _) =>
        target shouldBe Some(EntityId.fromValue(3L))
        steps shouldBe (8 to 12).toVector.map(land(_, 8))
        cost shouldBe 1024L
      case other => fail(s"Unexpected result [$other]")
    }
  }

  it should "stay between the exact optimum and the optimum through the chunk graph on random maps" in {
    val fixture = Fixture(MapSize(width = 40, height = 24))
    val mapSize = fixture.mapSize
    val random = Random(17L)
    val landValues = Vector(0, 1, 1, 1, 1, 1, 2, 3, 4)
    val waterValues = Vector(0, 0, 1, 1, 2)
    val kinds = "jjpps.."
    var found = 0
    var layered = 0
    var shortened = 0
    var escaped = 0

    (0 until 8).foreach { round =>
      def any(): TileCoordinate = tile(random.nextInt(mapSize.width), random.nextInt(mapSize.height))
      (0 until 30).foreach(_ => fixture.paint(layer = OnLand, at = any(), value = landValues(random.nextInt(landValues.size))))
      (0 until 25).foreach(_ => fixture.paint(layer = OnWater, at = any(), value = waterValues(random.nextInt(waterValues.size))))
      (0 until 8).foreach(_ => fixture.raise(at = any(), height = Vector(0, 0, 0, 1, 1, 2)(random.nextInt(6))))
      (0 until 8).foreach(_ => fixture.build(at = any(), kind = kinds(random.nextInt(kinds.length))))
      val exact = fixture.oracle(hierarchy = false)
      val hierarchy = fixture.oracle(hierarchy = true)

      (0 until 4).foreach { start =>
        val profile = Vector(Walker, Walker, Boat, Carter)(random.nextInt(4))
        val enterable = Vector(OnLand, OnWater, OnRoad)
          .map { layer =>
            MapContent
              .rowMajor(mapSize)
              .filter(position => fixture.registry.costs(profile)(layer).weights(fixture.tiles.classAt(layer, position)) > 0)
              .map(position => PathSearch.Step(layer = layer, tile = position))
          }
          .filter(_.nonEmpty)
        def pick(): PathSearch.Step = {
          val layer = enterable(random.nextInt(enterable.size))
          layer(random.nextInt(layer.size))
        }
        val from = pick()
        val exactDistances = exact.distancesFrom(profile = profile, from = from)
        val hierarchyDistances = hierarchy.distancesFrom(profile = profile, from = from)

        (0 until 12).foreach { query =>
          val count = 1 + random.nextInt(3)
          val targets =
            if (count == 1) Vector(PathSearch.Target(step = pick(), entity = None))
            else Vector.fill(count)(PathSearch.Target(step = pick(), entity = Some(EntityId.fromValue(1L + random.nextInt(4)))))
          val maxCost = if (random.nextInt(4) > 0) Long.MaxValue else random.nextInt(20000).toLong
          val result = fixture.find(profile = profile, from = from, targets = targets, maxCost = maxCost)
          val bound = hierarchy.evaluate(distances = hierarchyDistances, targets = targets, maxCost = maxCost)
          val best = exact.evaluate(distances = exactDistances, targets = targets, maxCost = Long.MaxValue)

          withClue(s"round [$round], start [$start], query [$query]: ") {
            fixture.find(profile = profile, from = from, targets = targets, maxCost = maxCost) shouldBe result
            result match {
              case PathSearch.Result.Found(target, steps, cost, _) =>
                bound.map(_._2) shouldBe Some(target)
                bound.exists(cost <= _._1) shouldBe true
                exact.distanceTo(distances = exactDistances, step = steps.last) should be <= cost
                steps.head shouldBe from
                targets.filter(_.step == steps.last).flatMap(_.entity).minOption shouldBe target
                fixture.priceOf(profile = profile, steps = steps) shouldBe Some(cost)
                found += 1
                if (steps.map(_.layer).distinct.size > 1) layered += 1
                if (bound.exists(cost < _._1)) shortened += 1
              case PathSearch.Result.NotFound(_) =>
                bound shouldBe None
                if (maxCost == Long.MaxValue) best shouldBe None: Unit
            }
          }
        }
      }

      Vector((OnLand, Walker), (OnWater, Boat)).foreach { (layer, profile) =>
        def isEnterable(at: TileCoordinate): Boolean =
          fixture.registry.costs(profile)(layer).weights(fixture.tiles.classAt(layer, at)) > 0
        val tiles = MapContent.rowMajor(mapSize)
        val borders = tiles.filter(at => (at.x % MapSize.ChunkSize == 0 || at.y % MapSize.ChunkSize == 0) && !isEnterable(at))
        val enterable = tiles.filter(isEnterable)

        random.shuffle(borders).take(6).foreach { start =>
          val from = PathSearch.Step(layer = layer, tile = start)
          val distances = exact.distancesFrom(profile = profile, from = from)
          val targets = Vector(
            PathSearch
              .Target(step = PathSearch.Step(layer = layer, tile = enterable(random.nextInt(enterable.size))), entity = None)
          )
          val best = exact.evaluate(distances = distances, targets = targets, maxCost = Long.MaxValue)

          withClue(s"round [$round], layer [$layer], unenterable start [${start.x}, ${start.y}]: ") {
            fixture.find(profile = profile, from = from, targets = targets) match {
              case PathSearch.Result.Found(_, steps, cost, _) =>
                best.exists(_._1 <= cost) shouldBe true
                steps.head shouldBe from
                fixture.priceOf(profile = profile, steps = steps) shouldBe Some(cost)
                if (mapSize.chunkIndex(steps(1).tile) != mapSize.chunkIndex(start)) escaped += 1
              case PathSearch.Result.NotFound(_) =>
                best shouldBe None
            }
          }
        }
      }
    }

    found should be > 60
    layered should be > 5
    shortened should be > 5
    escaped should be > 3
  }
}

object GridSearchSpec {
  val OnLand: Int = 0
  val OnWater: Int = 1
  val OnRoad: Int = 2

  val Walker: Int = 0
  val Boat: Int = 1
  val Carter: Int = 2

  object Ground extends TileLayers {
    val land: TileLayer.OfInt = intLayer("test.ground")
    val depth: TileLayer.OfInt = intLayer("test.depth")
  }

  val Land: MovementLayer = MovementLayer(
    name = "test.land",
    kind = MovementLayer.Kind.Grid,
    classes = Vector("grass", "mud", "rock", "ramp"),
    terrain = Some(Ground.land)
  )
  val Water: MovementLayer = MovementLayer(
    name = "test.water",
    kind = MovementLayer.Kind.Grid,
    classes = Vector("shallow", "deep"),
    terrain = Some(Ground.depth)
  )
  val Road: MovementLayer = MovementLayer(name = "test.road", kind = MovementLayer.Kind.Network, classes = Vector("road"))
  val Ford: Transition = Transition(name = "test.ford", from = Land.name, to = Water.name, cost = 64)
  val Steps: Transition = Transition(name = "test.steps", from = Road.name, to = Land.name, cost = 128)

  val Profiles: Vector[CostProfile] = Vector(
    CostProfile(
      name = "test.walker",
      layers = Vector(
        CostProfile.Layer(
          layer = Land.name,
          weights = Vector(CostProfile.Weight("grass", 1), CostProfile.Weight("mud", 3), CostProfile.Weight("ramp", 2)),
          ramps = Vector("ramp")
        ),
        CostProfile.Layer(layer = Water.name, weights = Vector(CostProfile.Weight("shallow", 5))),
        CostProfile.Layer(layer = Road.name, weights = Vector(CostProfile.Weight("road", 1)))
      ),
      maxStep = 1,
      transitions = Vector(Ford.name, Steps.name)
    ),
    CostProfile(
      name = "test.boat",
      layers = Vector(
        CostProfile.Layer(layer = Water.name, weights = Vector(CostProfile.Weight("shallow", 2), CostProfile.Weight("deep", 1)))
      )
    ),
    CostProfile(
      name = "test.carter",
      layers = Vector(
        CostProfile.Layer(layer = Road.name, weights = Vector(CostProfile.Weight("road", 1))),
        CostProfile.Layer(layer = Land.name, weights = Vector(CostProfile.Weight("grass", 2)))
      ),
      maxStep = 1,
      transitions = Vector(Steps.name)
    )
  )

  final class Surfaced(typeName: String, surfaces: Vector[Placement.Surface], passages: Vector[Placement.Passage])
      extends EntityType(
        name = typeName,
        phase = Phase.Terrain,
        placement = Some(
          Placement(
            variants = Vector(Placement.Variant(footprint = Footprint.rectangle(width = 1, height = 1), passages = passages)),
            surfaces = surfaces
          )
        )
      ) {
    override def update(context: EntityContext.Update): WakeRequest = WakeRequest.Never
  }

  val Kinds: String = "jps"

  val Types: Vector[Surfaced] = Vector(
    Surfaced(
      typeName = "test.jetty",
      surfaces = Vector(Placement.Surface(Land.name, "mud"), Placement.Surface(Water.name, "shallow")),
      passages = Vector(Placement.Passage(Ford.name, TileOffset(0, 0)))
    ),
    Surfaced(
      typeName = "test.paving",
      surfaces = Vector(Placement.Surface(Road.name, "road"), Placement.Surface(Land.name, "grass")),
      passages = Vector.empty
    ),
    Surfaced(
      typeName = "test.stairway",
      surfaces = Vector(Placement.Surface(Road.name, "road"), Placement.Surface(Land.name, "grass")),
      passages = Vector(Placement.Passage(Steps.name, TileOffset(0, 0)))
    )
  )

  def tile(x: Int, y: Int): TileCoordinate = TileCoordinate(x = x, y = y)

  def land(x: Int, y: Int): PathSearch.Step = PathSearch.Step(layer = OnLand, tile = tile(x, y))

  def water(x: Int, y: Int): PathSearch.Step = PathSearch.Step(layer = OnWater, tile = tile(x, y))

  def street(x: Int, y: Int): PathSearch.Step = PathSearch.Step(layer = OnRoad, tile = tile(x, y))

  def to(step: PathSearch.Step): Vector[PathSearch.Target] = Vector(PathSearch.Target(step = step, entity = None))

  final class Fixture(val mapSize: MapSize) {
    private val terrain: Vector[TileLayer.OfInt] = Vector(Ground.land, Ground.depth)
    private val placed: mutable.TreeMap[TileCoordinate, Int] = mutable.TreeMap.empty

    val registry: MovementRegistry = MovementRegistry(
      movementLayers = Seq(Land, Water, Road),
      costProfiles = Profiles,
      moduleTransitions = Seq(Ford, Steps),
      tileLayers = LayerRegistry(Ground.layers),
      registry = EntityTypeRegistry(Types)
    )
    val store: MapStore = MapStore(
      MapContent
        .flat(mapSize)
        .copy(layers =
          terrain
            .zip(Vector(1, 0))
            .map((layer, value) => ColumnState.IntValues(layer.name, Vector.fill(mapSize.width * mapSize.height)(value)))
        ),
      LayerRegistry(Ground.layers)
    )
    val tiles: MovementTiles = MovementTiles(mapStore = store, registry = registry)
    val network: NetworkGraph = NetworkGraph(size = mapSize, layer = OnRoad, tiles = tiles)
    val search: PathSearch = PathSearch(size = mapSize, registry = registry, tiles = tiles, graphOf = _ => network)

    def paint(layer: Int, at: TileCoordinate, value: Int): Unit = {
      store.set(layer = terrain(layer), tile = at, value = value)
      refresh(at)
    }

    def raise(at: TileCoordinate, height: Int): Unit =
      if (store.height(at) != height) {
        store.setHeight(at, height)
        tiles.heightChanged(at)
      }

    def build(at: TileCoordinate, kind: Char): Unit = {
      val typeIndex = Kinds.indexOf(kind)
      if (typeIndex < 0) placed -= at else placed(at) = typeIndex
      refresh(at)
      network.rebuild(Vector(at)): Unit
    }

    def find(
      profile: Int,
      from: PathSearch.Step,
      targets: Vector[PathSearch.Target],
      maxCost: Long = Long.MaxValue
    ): PathSearch.Result =
      search.search(profile = profile, from = from, targets = targets, maxCost = maxCost)

    def oracle(hierarchy: Boolean): SearchOracle =
      SearchOracle(size = mapSize, registry = registry, tiles = tiles, hierarchy = hierarchy)

    def priceOf(profile: Int, steps: Vector[PathSearch.Step]): Option[Long] = {
      val exact = oracle(hierarchy = false)
      val moves = steps.zip(steps.tail).map((first, second) => exact.costOf(profile = profile, from = first, to = second))
      Option.when(moves.forall(_.isDefined))(moves.flatten.sum)
    }

    def verify(profile: Int, from: PathSearch.Step, target: PathSearch.Step): Vector[PathSearch.Step] =
      find(profile = profile, from = from, targets = to(target)) match {
        case PathSearch.Result.Found(_, steps, cost, _) =>
          oracle(hierarchy = false).search(profile = profile, from = from, targets = to(target), maxCost = Long.MaxValue) match {
            case Some((best, _)) if best == cost && priceOf(profile = profile, steps = steps).contains(cost) => steps
            case other => throw IllegalStateException(s"Expected the exact cost [$other] for steps [$steps] costing [$cost]")
          }
        case other => throw IllegalStateException(s"Unexpected result [$other]")
      }

    private def refresh(at: TileCoordinate): Unit =
      tiles.refresh(
        tile = at,
        surfaceOf = placed.get(at),
        transitions =
          placed.get(at).toVector.flatMap(Types(_).placement.toVector.flatMap(_.variants.head.passages)).map { passage =>
            registry.transitionOf(name = passage.transition, user = "test")
          }
      ): Unit
  }
}
