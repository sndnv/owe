package io.github.sndnv.owe.simulation.movement

import io.github.sndnv.owe.api.entity.EntityContext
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

import scala.collection.immutable.SortedSet
import scala.collection.mutable
import scala.util.Random

class GridGraphSpec extends AnyFlatSpec with Matchers {
  import GridGraphSpec.Boat
  import GridGraphSpec.Fixture
  import GridGraphSpec.Hauler
  import GridGraphSpec.OnLand
  import GridGraphSpec.OnWater
  import GridGraphSpec.Profiles
  import GridGraphSpec.Walker
  import GridGraphSpec.tile

  "A GridGraph" should "step to the eight neighbours at straight and diagonal costs times the weight of the entered tile" in {
    val fixture = Fixture(MapSize(width = 16, height = 16))
    fixture.paint(layer = OnLand, at = tile(5, 4), value = 2)
    val land = fixture.graphs(OnLand)

    land.stepsFrom(profile = Walker, tile = tile(4, 4)) shouldBe Vector(
      GridGraph.Step(direction = 0, to = tile(4, 3), cost = 256),
      GridGraph.Step(direction = 1, to = tile(5, 3), cost = 362),
      GridGraph.Step(direction = 2, to = tile(5, 4), cost = 768),
      GridGraph.Step(direction = 3, to = tile(5, 5), cost = 362),
      GridGraph.Step(direction = 4, to = tile(4, 5), cost = 256),
      GridGraph.Step(direction = 5, to = tile(3, 5), cost = 362),
      GridGraph.Step(direction = 6, to = tile(3, 4), cost = 256),
      GridGraph.Step(direction = 7, to = tile(3, 3), cost = 362)
    )
    land.stepsFrom(profile = Walker, tile = tile(0, 0)) shouldBe Vector(
      GridGraph.Step(direction = 2, to = tile(1, 0), cost = 256),
      GridGraph.Step(direction = 3, to = tile(1, 1), cost = 362),
      GridGraph.Step(direction = 4, to = tile(0, 1), cost = 256)
    )
    land.stepsFrom(profile = Walker, tile = tile(15, 15)) shouldBe Vector(
      GridGraph.Step(direction = 0, to = tile(15, 14), cost = 256),
      GridGraph.Step(direction = 6, to = tile(14, 15), cost = 256),
      GridGraph.Step(direction = 7, to = tile(14, 14), cost = 362)
    )
    fixture.graphs(OnWater).stepsFrom(profile = Boat, tile = tile(0, 0)).map(_.cost) shouldBe Vector(512, 724, 512)
    land.stepsFrom(profile = Boat, tile = tile(4, 4)) shouldBe Vector.empty
  }

  it should "drop steps into blocked tiles and diagonal steps past a blocked corner" in {
    val fixture = Fixture(MapSize(width = 16, height = 16))
    fixture.paint(layer = OnLand, at = tile(4, 3), value = 0)
    fixture.paint(layer = OnLand, at = tile(5, 5), value = 3)

    fixture.graphs(OnLand).stepsFrom(profile = Walker, tile = tile(4, 4)) shouldBe Vector(
      GridGraph.Step(direction = 2, to = tile(5, 4), cost = 256),
      GridGraph.Step(direction = 4, to = tile(4, 5), cost = 256),
      GridGraph.Step(direction = 5, to = tile(3, 5), cost = 362),
      GridGraph.Step(direction = 6, to = tile(3, 4), cost = 256)
    )
  }

  it should "drop steps above the maximum step unless either tile is a ramp, and diagonal steps past a cliff corner" in {
    val fixture = Fixture(MapSize(width = 16, height = 16))
    fixture.raise(at = tile(4, 3), height = 1)
    fixture.raise(at = tile(5, 4), height = 2)
    fixture.raise(at = tile(4, 5), height = -2)
    fixture.paint(layer = OnLand, at = tile(4, 5), value = 4)
    fixture.paint(layer = OnLand, at = tile(8, 8), value = 4)
    fixture.raise(at = tile(8, 7), height = 3)
    fixture.raise(at = tile(10, 9), height = -1)
    fixture.raise(at = tile(11, 9), height = 1)
    fixture.raise(at = tile(13, 13), height = Int.MaxValue)
    fixture.raise(at = tile(13, 14), height = Int.MinValue)
    val land = fixture.graphs(OnLand)

    land.stepsFrom(profile = Walker, tile = tile(4, 4)) shouldBe Vector(
      GridGraph.Step(direction = 0, to = tile(4, 3), cost = 256),
      GridGraph.Step(direction = 4, to = tile(4, 5), cost = 512),
      GridGraph.Step(direction = 5, to = tile(3, 5), cost = 362),
      GridGraph.Step(direction = 6, to = tile(3, 4), cost = 256),
      GridGraph.Step(direction = 7, to = tile(3, 3), cost = 362)
    )
    land.stepsFrom(profile = Walker, tile = tile(8, 7)) shouldBe Vector(
      GridGraph.Step(direction = 4, to = tile(8, 8), cost = 512)
    )
    land.stepsFrom(profile = Walker, tile = tile(8, 8)).find(_.direction == 0) shouldBe Some(
      GridGraph.Step(direction = 0, to = tile(8, 7), cost = 256)
    )
    land.stepsFrom(profile = Walker, tile = tile(10, 10)).map(_.direction) shouldBe Vector(0, 2, 3, 4, 5, 6, 7)
    land.stepsFrom(profile = Walker, tile = tile(13, 13)) shouldBe Vector.empty
  }

  it should "place one transition in the middle of short runs and one at each end of long runs along chunk borders" in {
    val fixture = Fixture(MapSize(width = 32, height = 16))
    fixture.paint(layer = OnLand, at = tile(15, 6), value = 0)
    fixture.paint(layer = OnLand, at = tile(16, 12), value = 3)
    fixture.raise(at = tile(15, 15), height = 3)
    fixture.raise(at = tile(16, 15), height = 3)
    val rows = Vector(0, 5, 9, 13, 15)

    val left = fixture.graphs(OnLand).chunk(profile = Walker, chunk = 0)
    val right = fixture.graphs(OnLand).chunk(profile = Walker, chunk = 1)

    left.nodes shouldBe rows.map(tile(15, _))
    left.crossings shouldBe rows.zipWithIndex.map((y, node) => GridGraph.Crossing(from = node, to = tile(16, y), cost = 256))
    left.edges.collect { case edge if edge.from == 0 && edge.to == 1 => edge.cost } shouldBe Vector(1280L)
    left.edges.collect { case edge if edge.from == 1 && edge.to == 2 => edge.cost } shouldBe Vector(1386L)
    left.edges.filter(edge => edge.from == 4 || edge.to == 4) shouldBe Vector.empty
    right.nodes shouldBe rows.map(tile(16, _))
    right.crossings shouldBe rows.zipWithIndex.map((y, node) => GridGraph.Crossing(from = node, to = tile(15, y), cost = 256))
    left shouldBe fixture.oracle(layer = OnLand, profile = Walker).chunk(0)
    right shouldBe fixture.oracle(layer = OnLand, profile = Walker).chunk(1)
  }

  it should "end runs along chunk borders at a cliff on either side of the border" in {
    val fixture = Fixture(MapSize(width = 32, height = 16))
    (0 until 16).foreach { y =>
      fixture.raise(at = tile(15, y), height = if (y < 8) 0 else 2)
      fixture.raise(at = tile(16, y), height = 1)
    }
    val rows = Vector(0, 7, 8, 15)

    fixture.graphs(OnLand).chunk(profile = Walker, chunk = 0).nodes shouldBe rows.map(tile(15, _))
    fixture.graphs(OnLand).chunk(profile = Walker, chunk = 1).nodes shouldBe rows.map(tile(16, _))
  }

  it should "build the graphs of partial chunks at the map edges" in {
    val fixture = Fixture(MapSize(width = 20, height = 18))
    val land = fixture.graphs(OnLand)

    land.chunk(profile = Walker, chunk = 0) shouldBe GridGraph.Chunk(
      nodes = Vector(tile(15, 0), tile(0, 15), tile(15, 15)),
      crossings = Vector(
        GridGraph.Crossing(from = 0, to = tile(16, 0), cost = 256),
        GridGraph.Crossing(from = 1, to = tile(0, 16), cost = 256),
        GridGraph.Crossing(from = 2, to = tile(16, 15), cost = 256),
        GridGraph.Crossing(from = 2, to = tile(15, 16), cost = 256)
      ),
      edges = Vector(
        GridGraph.Edge(from = 0, to = 1, cost = 5430L),
        GridGraph.Edge(from = 0, to = 2, cost = 3840L),
        GridGraph.Edge(from = 1, to = 0, cost = 5430L),
        GridGraph.Edge(from = 1, to = 2, cost = 3840L),
        GridGraph.Edge(from = 2, to = 0, cost = 3840L),
        GridGraph.Edge(from = 2, to = 1, cost = 3840L)
      )
    )
    land.chunk(profile = Walker, chunk = 3) shouldBe GridGraph.Chunk(
      nodes = Vector(tile(16, 16), tile(17, 16)),
      crossings = Vector(
        GridGraph.Crossing(from = 0, to = tile(15, 16), cost = 256),
        GridGraph.Crossing(from = 1, to = tile(17, 15), cost = 256)
      ),
      edges = Vector(GridGraph.Edge(from = 0, to = 1, cost = 256L), GridGraph.Edge(from = 1, to = 0, cost = 256L))
    )
    (0 until 4).map(chunk => land.chunk(profile = Walker, chunk = chunk)) shouldBe
      (0 until 4).map(fixture.oracle(layer = OnLand, profile = Walker).chunk)
    land.stepsFrom(profile = Walker, tile = tile(19, 17)).map(_.direction) shouldBe Vector(0, 6, 7)
  }

  it should "add passable passage tiles to the graph of each cost profile" in {
    val fixture = Fixture(MapSize(width = 16, height = 16))
    fixture.toggle(tile(3, 3))
    fixture.toggle(tile(10, 12))
    val passages = Vector(tile(3, 3), tile(10, 12))

    fixture.graphs(OnLand).chunk(profile = Walker, chunk = 0) shouldBe GridGraph.Chunk(
      nodes = passages,
      crossings = Vector.empty,
      edges = Vector(GridGraph.Edge(from = 0, to = 1, cost = 3558L), GridGraph.Edge(from = 1, to = 0, cost = 3558L))
    )
    fixture.graphs(OnWater).chunk(profile = Boat, chunk = 0) shouldBe GridGraph.Chunk(
      nodes = passages,
      crossings = Vector.empty,
      edges = Vector(GridGraph.Edge(from = 0, to = 1, cost = 6092L), GridGraph.Edge(from = 1, to = 0, cost = 6092L))
    )
    fixture.graphs(OnLand).chunk(profile = Hauler, chunk = 0) shouldBe
      GridGraph.Chunk(nodes = passages, crossings = Vector.empty, edges = Vector.empty)
    fixture.graphs(OnLand).chunk(profile = Boat, chunk = 0) shouldBe
      GridGraph.Chunk(nodes = Vector.empty, crossings = Vector.empty, edges = Vector.empty)

    fixture.toggle(tile(3, 3))

    fixture.graphs(OnLand).chunk(profile = Walker, chunk = 0).nodes shouldBe Vector(tile(10, 12))
  }

  it should "cost paths inside a chunk beyond the range of an Int" in {
    val fixture = Fixture(MapSize(width = 16, height = 16))
    fixture.draw((0 until 16).map { y =>
      if (y % 2 == 0) "r" * 16 else if (y % 4 == 1) "." * 15 + "r" else "r" + "." * 15
    }*)
    fixture.toggle(tile(0, 0))
    fixture.toggle(tile(0, 14))
    val cost = 134L * 256 * CostProfile.MaxWeight

    cost should be > Int.MaxValue.toLong
    fixture.graphs(OnLand).chunk(profile = Hauler, chunk = 0).edges shouldBe Vector(
      GridGraph.Edge(from = 0, to = 1, cost = cost),
      GridGraph.Edge(from = 1, to = 0, cost = cost)
    )
  }

  it should "reuse a chunk graph until the versions of its chunk or of a neighbouring chunk change" in {
    val fixture = Fixture(MapSize(width = 48, height = 48))
    fixture.chunks: Unit

    fixture.rebuiltBy(fixture.paint(layer = OnLand, at = tile(20, 20), value = 2)) shouldBe fixture.around(Vector(OnLand), 4)
    fixture.rebuiltBy(fixture.raise(at = tile(2, 2), height = 1)) shouldBe fixture.around(Vector(OnLand, OnWater), 0)
    fixture.rebuiltBy(fixture.toggle(tile(40, 40))) shouldBe fixture.around(Vector(OnLand, OnWater), 8)
    fixture.rebuiltBy(fixture.paint(layer = OnWater, at = tile(40, 5), value = 2)) shouldBe fixture.around(Vector(OnWater), 2)
    fixture.rebuiltBy(fixture.paint(layer = OnLand, at = tile(20, 20), value = 2)) shouldBe Vector.empty
    fixture.rebuiltBy(fixture.raise(at = tile(2, 2), height = 1)) shouldBe Vector.empty
  }

  it should "reject chunks outside of the map" in {
    val land = Fixture(MapSize(width = 32, height = 16)).graphs(OnLand)

    an[IllegalArgumentException] should be thrownBy land.chunk(profile = Walker, chunk = 2)
    an[IllegalArgumentException] should be thrownBy land.chunk(profile = Walker, chunk = -1)
  }

  it should "cost the tiles of a chunk from any of its tiles and route between tiles through a set of chunks" in {
    val fixture = Fixture(MapSize(width = 32, height = 16))
    fixture.paint(layer = OnLand, at = tile(10, 10), value = 3)
    val land = fixture.graphs(OnLand)
    val within = land.costsWithin(profile = Walker, origin = tile(2, 8))

    within(tile(5, 11).indexInChunk) shouldBe 1086L
    within(tile(15, 8).indexInChunk) shouldBe 3328L
    within(tile(10, 10).indexInChunk) shouldBe GridGraph.Unreached
    land.costsWithin(profile = Walker, origin = tile(20, 3))(tile(16, 3).indexInChunk) shouldBe 1024L
    land.routeThrough(profile = Walker, from = tile(2, 8), to = tile(29, 8), chunks = SortedSet(0, 1)) shouldBe
      GridGraph.Route(tiles = (3 to 29).toVector.map(tile(_, 8)), cost = 6912L, expanded = 27)
    land.routeThrough(profile = Boat, from = tile(2, 8), to = tile(2, 8), chunks = SortedSet(0)) shouldBe
      GridGraph.Route(tiles = Vector.empty, cost = 0L, expanded = 0)
    an[IllegalArgumentException] should be thrownBy
      land.routeThrough(profile = Walker, from = tile(2, 8), to = tile(29, 8), chunks = SortedSet(0))
  }

  it should "cost the tiles of a chunk toward several seeds over the steps that enter them" in {
    val fixture = Fixture(MapSize(width = 32, height = 16))
    fixture.paint(layer = OnLand, at = tile(2, 8), value = 2)
    fixture.paint(layer = OnLand, at = tile(10, 10), value = 3)
    val land = fixture.graphs(OnLand)
    val toward = land.costsToward(profile = Walker, chunk = 0, seeds = Vector(tile(2, 8) -> 0L, tile(2, 8) -> 9L))
    val both = land.costsToward(profile = Walker, chunk = 0, seeds = Vector(tile(2, 8) -> 0L, tile(12, 8) -> 500L))

    toward(tile(2, 8).indexInChunk) shouldBe 0L
    toward(tile(3, 8).indexInChunk) shouldBe 768L
    land.costsWithin(profile = Walker, origin = tile(2, 8))(tile(3, 8).indexInChunk) shouldBe 256L
    toward(tile(5, 8).indexInChunk) shouldBe 1280L
    toward(tile(10, 10).indexInChunk) shouldBe 2772L
    both(tile(6, 8).indexInChunk) shouldBe 1536L
    both(tile(7, 8).indexInChunk) shouldBe 1780L
    land.costsToward(profile = Walker, chunk = 1, seeds = Vector.empty).toVector.distinct shouldBe Vector(GridGraph.Unreached)
  }

  it should "cost the tiles of a chunk toward seeds like a brute-force search on random maps" in {
    val fixture = Fixture(MapSize(width = 40, height = 24))
    val mapSize = fixture.mapSize
    val random = Random(19L)
    val landValues = Vector(0, 1, 1, 1, 1, 2, 3, 4)

    (0 until 6).foreach { round =>
      (0 until 150).foreach { _ =>
        val at = tile(random.nextInt(mapSize.width), random.nextInt(mapSize.height))
        if (random.nextInt(4) == 0) fixture.raise(at = at, height = random.nextInt(3) - 1)
        else fixture.paint(layer = OnLand, at = at, value = landValues(random.nextInt(landValues.size)))
      }

      (0 until 20).foreach { query =>
        val profile = Vector(Walker, Walker, Walker, Boat, Hauler)(random.nextInt(5))
        val chunk = random.nextInt(mapSize.chunkCount)
        val area = MapContent.rowMajor(mapSize).filter(mapSize.chunkIndex(_) == chunk)
        val seeds = Vector.fill(1 + random.nextInt(3))(area(random.nextInt(area.size)) -> random.nextInt(3000).toLong)
        val expected = fixture
          .oracle(layer = OnLand, profile = profile)
          .costsToward(seeds = seeds, inside = mapSize.chunkIndex(_) == chunk)
        val costs = fixture.graphs(OnLand).costsToward(profile = profile, chunk = chunk, seeds = seeds)

        withClue(s"round [$round], query [$query]: ") {
          area.map(found => costs(found.indexInChunk)) shouldBe area.map(found => expected(found.y * mapSize.width + found.x))
        }
      }
    }
  }

  it should "match a brute-force search inside chunks and through sets of chunks on random maps" in {
    val fixture = Fixture(MapSize(width = 40, height = 24))
    val mapSize = fixture.mapSize
    val random = Random(13L)
    val landValues = Vector(0, 1, 1, 1, 1, 2, 3, 4)
    var routed = 0

    (0 until 6).foreach { round =>
      (0 until 150).foreach { _ =>
        val at = tile(random.nextInt(mapSize.width), random.nextInt(mapSize.height))
        if (random.nextInt(4) == 0) fixture.raise(at = at, height = random.nextInt(3) - 1)
        else fixture.paint(layer = OnLand, at = at, value = landValues(random.nextInt(landValues.size)))
      }

      (0 until 30).foreach { query =>
        val profile = Vector(Walker, Walker, Walker, Boat, Hauler)(random.nextInt(5))
        val oracle = fixture.oracle(layer = OnLand, profile = profile)
        val from = tile(random.nextInt(mapSize.width), random.nextInt(mapSize.height))
        val to = tile(random.nextInt(mapSize.width), random.nextInt(mapSize.height))
        val origin = mapSize.chunkIndex(from)
        val chunks =
          if (random.nextBoolean()) SortedSet.from(0 until mapSize.chunkCount)
          else {
            SortedSet.from((0 until mapSize.chunkCount).filter { other =>
              Math.abs(other % mapSize.chunkColumns - origin % mapSize.chunkColumns) +
                Math.abs(other / mapSize.chunkColumns - origin / mapSize.chunkColumns) <= 1
            })
          }
        def index(found: TileCoordinate): Int = found.y * mapSize.width + found.x
        val area = MapContent.rowMajor(mapSize).filter(mapSize.chunkIndex(_) == origin)
        val inside = oracle.distancesFrom(origin = from, inside = mapSize.chunkIndex(_) == origin)
        val through = oracle.distancesFrom(origin = from, inside = found => chunks.contains(mapSize.chunkIndex(found)))
        val costs = fixture.graphs(OnLand).costsWithin(profile = profile, origin = from)

        withClue(s"round [$round], query [$query]: ") {
          area.map(found => costs(found.indexInChunk)) shouldBe area.map(found => inside(index(found)))
          if (through(index(to)) == Long.MaxValue) {
            an[IllegalArgumentException] should be thrownBy
              fixture.graphs(OnLand).routeThrough(profile = profile, from = from, to = to, chunks = chunks)
          } else {
            val route = fixture.graphs(OnLand).routeThrough(profile = profile, from = from, to = to, chunks = chunks)
            val moves = (from +: route.tiles).zip(route.tiles).map { (first, second) =>
              oracle
                .stepsFrom(first)
                .find(_.to == second)
                .filter(_ => chunks.contains(mapSize.chunkIndex(second)))
                .map(_.cost.toLong)
            }
            route.cost shouldBe through(index(to))
            route.tiles.lastOption.getOrElse(from) shouldBe to
            moves.filter(_.isEmpty) shouldBe Vector.empty
            moves.flatten.sum shouldBe route.cost
            routed += 1
          }
        }
      }
    }

    routed should be > 40
  }

  it should "match a brute-force build after every change and rebuild only the changed chunks and their neighbours" in {
    val fixture = Fixture(MapSize(width = 40, height = 24))
    val random = Random(11L)
    val landValues = Vector(0, 1, 1, 1, 1, 2, 3, 4)
    val waterValues = Vector(0, 1, 1, 2)
    var rebuilt = 0
    fixture.chunks: Unit

    (0 until 300).foreach { step =>
      val at = tile(random.nextInt(fixture.mapSize.width), random.nextInt(fixture.mapSize.height))
      val chunk = fixture.mapSize.chunkIndex(at)
      val found = random.nextInt(8) match {
        case 0 | 1 | 2 =>
          val value = landValues(random.nextInt(landValues.size))
          val layers = Vector(OnLand).filter(_ => !fixture.hasJetty(at) && fixture.terrainOf(OnLand, at) != value)
          fixture.rebuiltBy(fixture.paint(layer = OnLand, at = at, value = value)) -> fixture.around(layers, chunk)
        case 3 | 4 =>
          val value = waterValues(random.nextInt(waterValues.size))
          val layers = Vector(OnWater).filter(_ => !fixture.hasJetty(at) && fixture.terrainOf(OnWater, at) != value)
          fixture.rebuiltBy(fixture.paint(layer = OnWater, at = at, value = value)) -> fixture.around(layers, chunk)
        case 5 | 6 =>
          val height = random.nextInt(4) - 1
          val layers = Vector(OnLand, OnWater).filter(_ => fixture.store.height(at) != height)
          fixture.rebuiltBy(fixture.raise(at = at, height = height)) -> fixture.around(layers, chunk)
        case _ =>
          fixture.rebuiltBy(fixture.toggle(at)) -> fixture.around(Vector(OnLand, OnWater), chunk)
      }

      withClue(s"step [$step] at [${at.x}, ${at.y}]: ") {
        found._1 shouldBe found._2
        fixture.chunks.filter { case ((layer, profile, index), built) =>
          (step % 10 == 0 || found._1.contains((layer, profile, index))) &&
          built != fixture.oracle(layer = layer, profile = profile).chunk(index)
        } shouldBe Vector.empty
        if (step % 50 == 0) {
          (for {
            layer <- fixture.graphs.indices.toVector
            profile <- Profiles.indices.toVector
            from <- MapContent.rowMajor(fixture.mapSize)
            if fixture.graphs(layer).stepsFrom(profile = profile, tile = from) !=
              fixture.oracle(layer = layer, profile = profile).stepsFrom(from)
          } yield (layer, profile, from)) shouldBe Vector.empty: Unit
        }
      }
      rebuilt += found._1.size
    }

    rebuilt should be > 1000
    fixture.chunks.map(_._2.edges.size).sum should be > 100
    fixture.chunks.map(_._2.crossings.size).sum should be > 50
  }
}

object GridGraphSpec {
  val OnLand: Int = 0
  val OnWater: Int = 1

  val Walker: Int = 0
  val Boat: Int = 1
  val Hauler: Int = 2

  val Symbols: String = ".gmrp"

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
  val Ford: Transition = Transition(name = "test.ford", from = Land.name, to = Water.name, cost = 64)

  val Profiles: Vector[CostProfile] = Vector(
    CostProfile(
      name = "test.walker",
      layers = Vector(
        CostProfile.Layer(
          layer = Land.name,
          weights = Vector(CostProfile.Weight("grass", 1), CostProfile.Weight("mud", 3), CostProfile.Weight("ramp", 2)),
          ramps = Vector("ramp")
        ),
        CostProfile.Layer(layer = Water.name, weights = Vector(CostProfile.Weight("shallow", 5)))
      ),
      maxStep = 1
    ),
    CostProfile(
      name = "test.boat",
      layers = Vector(
        CostProfile.Layer(layer = Water.name, weights = Vector(CostProfile.Weight("shallow", 2), CostProfile.Weight("deep", 1)))
      )
    ),
    CostProfile(
      name = "test.hauler",
      layers = Vector(
        CostProfile.Layer(
          layer = Land.name,
          weights = Vector(CostProfile.Weight("mud", CostProfile.MaxWeight), CostProfile.Weight("rock", CostProfile.MaxWeight))
        )
      )
    )
  )

  val JettyClasses: Vector[Int] = Vector(Land.classValue("mud"), Water.classValue("shallow"))

  object Jetty
      extends EntityType(
        name = "test.jetty",
        phase = Phase.Terrain,
        placement = Some(
          Placement(
            variants = Vector(
              Placement.Variant(
                footprint = Footprint.rectangle(width = 1, height = 1),
                passages = Vector(Placement.Passage(Ford.name, TileOffset(0, 0)))
              )
            ),
            surfaces = Vector(Placement.Surface(Land.name, "mud"), Placement.Surface(Water.name, "shallow"))
          )
        )
      ) {
    override def update(context: EntityContext.Update): WakeRequest = WakeRequest.Never
  }

  def tile(x: Int, y: Int): TileCoordinate = TileCoordinate(x = x, y = y)

  final class Fixture(val mapSize: MapSize) {
    private val terrain: Vector[TileLayer.OfInt] = Vector(Ground.land, Ground.depth)
    private val jetties: mutable.TreeSet[TileCoordinate] = mutable.TreeSet.empty

    val registry: MovementRegistry = MovementRegistry(
      movementLayers = Seq(Land, Water),
      costProfiles = Profiles,
      moduleTransitions = Seq(Ford),
      tileLayers = LayerRegistry(Ground.layers),
      registry = EntityTypeRegistry(Seq(Jetty))
    )
    val store: MapStore = MapStore(
      MapContent
        .flat(mapSize)
        .copy(layers = terrain.map(layer => ColumnState.IntValues(layer.name, Vector.fill(mapSize.width * mapSize.height)(1)))),
      LayerRegistry(Ground.layers)
    )
    val tiles: MovementTiles = MovementTiles(mapStore = store, registry = registry)
    val graphs: Vector[GridGraph] =
      registry.gridLayers.map(layer => GridGraph(size = mapSize, layer = layer, tiles = tiles, registry = registry))

    def paint(layer: Int, at: TileCoordinate, value: Int): Unit = {
      store.set(layer = terrain(layer), tile = at, value = value)
      refresh(at)
    }

    def draw(rows: String*): Unit =
      rows.toVector.zipWithIndex.foreach { (row, y) =>
        row.toVector.zipWithIndex.foreach((symbol, x) => paint(layer = OnLand, at = tile(x, y), value = Symbols.indexOf(symbol)))
      }

    def raise(at: TileCoordinate, height: Int): Unit =
      if (store.height(at) != height) {
        store.setHeight(at, height)
        tiles.heightChanged(at)
      }

    def toggle(at: TileCoordinate): Unit = {
      if (jetties.contains(at)) jetties -= at else jetties += at
      refresh(at)
    }

    def hasJetty(at: TileCoordinate): Boolean =
      jetties.contains(at)

    def terrainOf(layer: Int, at: TileCoordinate): Int =
      store.get(terrain(layer), at)

    def oracle(layer: Int, profile: Int): GridOracle =
      GridOracle(
        size = mapSize,
        classOf = at => if (jetties.contains(at)) JettyClasses(layer) else terrainOf(layer, at),
        heightOf = store.height,
        passageAt = jetties.contains,
        costs = registry.costs(profile)(layer)
      )

    def chunks: Vector[((Int, Int, Int), GridGraph.Chunk)] =
      for {
        layer <- graphs.indices.toVector
        profile <- Profiles.indices.toVector
        chunk <- (0 until mapSize.chunkCount).toVector
      } yield (layer, profile, chunk) -> graphs(layer).chunk(profile = profile, chunk = chunk)

    def rebuiltBy(change: => Unit): Vector[(Int, Int, Int)] = {
      val before = chunks
      change
      chunks.zip(before).collect { case ((key, current), (_, earlier)) if !(current eq earlier) => key }
    }

    def around(layers: Vector[Int], chunk: Int): Vector[(Int, Int, Int)] = {
      val column = chunk % mapSize.chunkColumns
      val row = chunk / mapSize.chunkColumns
      for {
        layer <- layers
        profile <- Profiles.indices.toVector
        other <- (0 until mapSize.chunkCount).toVector
        if Math.abs(other % mapSize.chunkColumns - column) + Math.abs(other / mapSize.chunkColumns - row) <= 1
      } yield (layer, profile, other)
    }

    private def refresh(at: TileCoordinate): Unit =
      tiles.refresh(
        tile = at,
        surfaceOf = Option.when(jetties.contains(at))(0),
        transitions = if (jetties.contains(at)) Vector(0) else Vector.empty
      ): Unit
  }
}
