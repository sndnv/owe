package io.github.sndnv.owe.simulation.movement

import io.github.sndnv.owe.api.entity.EntityContext
import io.github.sndnv.owe.api.entity.EntityType
import io.github.sndnv.owe.api.entity.Phase
import io.github.sndnv.owe.api.entity.WakeRequest
import io.github.sndnv.owe.api.map.Footprint
import io.github.sndnv.owe.api.map.MapSize
import io.github.sndnv.owe.api.map.TileCoordinate
import io.github.sndnv.owe.api.movement.CostProfile
import io.github.sndnv.owe.api.movement.Hub
import io.github.sndnv.owe.api.movement.Movement
import io.github.sndnv.owe.api.movement.MovementLayer
import io.github.sndnv.owe.api.placement.Placement
import io.github.sndnv.owe.simulation.map.LayerRegistry
import io.github.sndnv.owe.simulation.map.MapContent
import io.github.sndnv.owe.simulation.map.MapStore
import io.github.sndnv.owe.simulation.store.EntityTypeRegistry
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import scala.util.Random

class HubTreeSpec extends AnyFlatSpec with Matchers {
  import HubTreeSpec.Cart
  import HubTreeSpec.Fixture
  import HubTreeSpec.Walker
  import HubTreeSpec.tile

  "A HubTree" should "give every tile its cost to the nearest root and the route there" in {
    val fixture = Fixture()
    fixture.draw("rrrrrrr", "...r...", "...r...")
    val tree = fixture.tree(profile = Walker, direction = Hub.Direction.To, roots = Vector(tile(5, 0)))

    fixture.costs(tree, tile(0, 0), tile(1, 0), tile(3, 1), tile(3, 2), tile(4, 0), tile(5, 0), tile(6, 0), tile(0, 1)) shouldBe
      Vector(Some(1280L), Some(1024L), Some(768L), Some(1024L), Some(256L), Some(0L), Some(256L), None)
    fixture.route(tree, tile(3, 2)) shouldBe Vector(tile(3, 2), tile(3, 1), tile(3, 0), tile(4, 0), tile(5, 0))
    fixture.route(tree, tile(0, 0)) shouldBe (0 to 5).toVector.map(tile(_, 0))
    fixture.route(tree, tile(6, 0)) shouldBe Vector(tile(6, 0), tile(5, 0))
    fixture.route(tree, tile(5, 0)) shouldBe Vector(tile(5, 0))
    tree.roots shouldBe Vector(tile(5, 0))
    tree.keys shouldBe Vector(tile(0, 0).value)
  }

  it should "give every tile its cost from the root and the route there" in {
    val fixture = Fixture()
    fixture.draw("rrrrrrr", "...r...", "...r...")
    val tree = fixture.tree(profile = Walker, direction = Hub.Direction.From, roots = Vector(tile(1, 0)))

    fixture.costs(tree, tile(6, 0), tile(3, 2), tile(0, 0), tile(2, 0), tile(1, 0), tile(4, 1)) shouldBe
      Vector(Some(1280L), Some(1024L), Some(256L), Some(256L), Some(0L), None)
    fixture.route(tree, tile(6, 0)) shouldBe (1 to 6).toVector.map(tile(_, 0))
    fixture.route(tree, tile(3, 2)) shouldBe Vector(tile(1, 0), tile(2, 0), tile(3, 0), tile(3, 1), tile(3, 2))
    fixture.route(tree, tile(2, 0)) shouldBe Vector(tile(1, 0), tile(2, 0))
    fixture.route(tree, tile(0, 0)) shouldBe Vector(tile(1, 0), tile(0, 0))
    fixture.route(tree, tile(1, 0)) shouldBe Vector(tile(1, 0))
  }

  it should "weigh the tiles a walker enters in its own direction" in {
    val fixture = Fixture()
    fixture.draw("rrgrr")
    val towards = fixture.tree(profile = Walker, direction = Hub.Direction.To, roots = Vector(tile(2, 0)))
    val outwards = fixture.tree(profile = Walker, direction = Hub.Direction.From, roots = Vector(tile(2, 0)))

    fixture.costs(towards, tile(4, 0), tile(0, 0)) shouldBe Vector(Some(1280L), Some(1280L))
    fixture.costs(outwards, tile(4, 0), tile(0, 0)) shouldBe Vector(Some(512L), Some(512L))
    fixture.costs(fixture.tree(profile = Walker, direction = Hub.Direction.To, roots = Vector(tile(0, 0))), tile(4, 0)) shouldBe
      Vector(Some(1792L))

    val blocked = fixture.tree(profile = Cart, direction = Hub.Direction.To, roots = Vector(tile(0, 0)))
    fixture.costs(blocked, tile(4, 0), tile(3, 0), tile(2, 0), tile(1, 0)) shouldBe
      Vector(None, None, Some(512L), Some(256L))
    fixture.route(blocked, tile(2, 0)) shouldBe Vector(tile(2, 0), tile(1, 0), tile(0, 0))
    val leaving = fixture.tree(profile = Cart, direction = Hub.Direction.From, roots = Vector(tile(2, 0)))
    fixture.costs(leaving, tile(4, 0), tile(0, 0)) shouldBe Vector(Some(512L), Some(512L))
    fixture.costs(
      fixture.tree(profile = Cart, direction = Hub.Direction.From, roots = Vector(tile(0, 0))),
      tile(2, 0),
      tile(4, 0)
    ) shouldBe
      Vector(None, None)
  }

  it should "follow the profile's height limit and ramps" in {
    val fixture = Fixture()
    fixture.draw("rrrrr")
    fixture.raise(tile(2, 0), 1)

    fixture.costs(fixture.tree(profile = Walker, direction = Hub.Direction.To, roots = Vector(tile(0, 0))), tile(4, 0)) shouldBe
      Vector(Some(1024L))
    fixture.costs(
      fixture.tree(profile = Cart, direction = Hub.Direction.To, roots = Vector(tile(0, 0))),
      tile(4, 0),
      tile(2, 0)
    ) shouldBe
      Vector(None, None)
    fixture.costs(fixture.tree(profile = Cart, direction = Hub.Direction.From, roots = Vector(tile(2, 0))), tile(4, 0)) shouldBe
      Vector(None)

    fixture.raise(tile(2, 0), 2)
    fixture.costs(fixture.tree(profile = Walker, direction = Hub.Direction.To, roots = Vector(tile(0, 0))), tile(4, 0)) shouldBe
      Vector(None)
    fixture.set(tile(2, 0), 'p')
    fixture.costs(fixture.tree(profile = Walker, direction = Hub.Direction.To, roots = Vector(tile(0, 0))), tile(4, 0)) shouldBe
      Vector(Some(1280L))
    fixture.costs(fixture.tree(profile = Walker, direction = Hub.Direction.From, roots = Vector(tile(0, 0))), tile(4, 0)) shouldBe
      Vector(Some(1280L))
  }

  it should "go the cheaper way around a loop" in {
    val fixture = Fixture()
    fixture.draw("rrrr", "r..r", "rrrr")
    val tree = fixture.tree(profile = Walker, direction = Hub.Direction.To, roots = Vector(tile(3, 2)))

    fixture.costs(tree, tile(1, 0), tile(0, 0), tile(0, 2)) shouldBe Vector(Some(1024L), Some(1280L), Some(768L))
    fixture.route(tree, tile(1, 0)) shouldBe Vector(tile(1, 0), tile(2, 0), tile(3, 0), tile(3, 1), tile(3, 2))

    fixture.set(tile(3, 1), 'g')
    val detour = fixture.tree(profile = Walker, direction = Hub.Direction.To, roots = Vector(tile(3, 2)))
    fixture.costs(detour, tile(1, 0)) shouldBe Vector(Some(1536L))
    fixture.route(detour, tile(1, 0)) shouldBe
      Vector(tile(1, 0), tile(0, 0), tile(0, 1), tile(0, 2), tile(1, 2), tile(2, 2), tile(3, 2))
    val outwards = fixture.tree(profile = Walker, direction = Hub.Direction.From, roots = Vector(tile(0, 0)))
    fixture.costs(outwards, tile(0, 0), tile(2, 2), tile(3, 1)) shouldBe Vector(Some(0L), Some(1024L), Some(1792L))
  }

  it should "reach roots in several components and nothing outside of them" in {
    val fixture = Fixture()
    fixture.draw("rrr.rrr.rr")
    val tree = fixture.tree(profile = Walker, direction = Hub.Direction.To, roots = Vector(tile(0, 0), tile(6, 0)))

    tree.keys shouldBe Vector(tile(0, 0).value, tile(4, 0).value)
    fixture.costs(tree, tile(2, 0), tile(4, 0), tile(8, 0), tile(3, 0)) shouldBe Vector(Some(512L), Some(512L), None, None)
    val empty = fixture.tree(profile = Walker, direction = Hub.Direction.To, roots = Vector.empty)
    empty.keys shouldBe Vector.empty
    fixture.costs(empty, tile(0, 0), tile(3, 0)) shouldBe Vector(None, None)
  }

  it should "cost exactly what A* finds, along valid routes, in both directions" in {
    val random = Random(9L)
    (0 until 60).foreach { _ =>
      val fixture = Fixture()
      MapContent.rowMajor(HubTreeSpec.mapSize).foreach { at =>
        val roll = random.nextInt(20)
        fixture.paint(at, if (roll < 11) 'r' else if (roll < 13) 'g' else if (roll < 15) 'p' else '.')
        if (random.nextInt(5) == 0) fixture.raise(at, random.nextInt(3))
      }
      fixture.rebuild()
      val profile = random.nextInt(2)
      val network = MapContent.rowMajor(HubTreeSpec.mapSize).filter(fixture.tiles.classAt(0, _) != 0)
      val roots = random.shuffle(network).take(1 + random.nextInt(3)).sorted
      val towards = fixture.tree(profile = profile, direction = Hub.Direction.To, roots = roots)
      val outwards = fixture.tree(profile = profile, direction = Hub.Direction.From, roots = roots.take(1))
      val again = fixture.tree(profile = profile, direction = Hub.Direction.To, roots = roots)

      MapContent.rowMajor(HubTreeSpec.mapSize).foreach { at =>
        val reached = towards.reach(at)
        reached.map(_.cost) shouldBe fixture.searched(profile = profile, from = at, to = roots)
        reached.foreach { found =>
          val route = towards.routeOf(found)
          route.head shouldBe at
          roots should contain(route.last)
          fixture.costOf(profile, route) shouldBe found.cost
          again.reach(at).map(again.routeOf) shouldBe Some(route)
        }
        val left = outwards.reach(at)
        left.map(_.cost) shouldBe roots.headOption
          .flatMap(root => fixture.searched(profile = profile, from = root, to = Vector(at)))
        left.foreach { found =>
          val route = outwards.routeOf(found)
          route.head shouldBe roots.head
          route.last shouldBe at
          fixture.costOf(profile, route) shouldBe found.cost
        }
      }
    }
  }

  it should "settle only as far as its lookups need" in {
    val fixture = Fixture()
    fixture.draw(Vector.fill(8)("r" * 12)*)
    val tree = fixture.tree(profile = Walker, direction = Hub.Direction.To, roots = Vector(tile(0, 0)))

    tree.settled shouldBe 0
    fixture.costs(tree, tile(0, 0)) shouldBe Vector(Some(0L))
    tree.settled shouldBe 1
    fixture.costs(tree, tile(1, 0)) shouldBe Vector(Some(256L))
    tree.settled shouldBe 3
    fixture.costs(tree, tile(3, 0)) shouldBe Vector(Some(768L))
    tree.settled shouldBe 10
    fixture.costs(tree, tile(1, 0)) shouldBe Vector(Some(256L))
    tree.settled shouldBe 10
    tree.reach(tile(9, 7), 768L) shouldBe None
    tree.settled shouldBe 10
    fixture.costs(tree, tile(11, 0)) shouldBe Vector(Some(2816L))
    tree.settled shouldBe 66
    fixture.costs(tree, tile(11, 7)) shouldBe Vector(Some(4608L))
    tree.settled shouldBe 93
  }

  it should "settle nothing for tiles off its network" in {
    val fixture = Fixture()
    fixture.draw("rrr.r")
    val tree = fixture.tree(profile = Walker, direction = Hub.Direction.To, roots = Vector(tile(0, 0)))

    fixture.costs(tree, tile(3, 0), tile(2, 1)) shouldBe Vector(None, None)
    tree.settled shouldBe 0
  }

  it should "answer every lookup as A* does within its limit, with routes that don't depend on what was looked up before" in {
    val random = Random(11L)
    (0 until 60).foreach { _ =>
      val fixture = Fixture()
      MapContent.rowMajor(HubTreeSpec.mapSize).foreach { at =>
        val roll = random.nextInt(20)
        fixture.paint(at, if (roll < 11) 'r' else if (roll < 13) 'g' else if (roll < 15) 'p' else '.')
        if (random.nextInt(5) == 0) fixture.raise(at, random.nextInt(3))
      }
      fixture.rebuild()
      val profile = random.nextInt(2)
      val network = MapContent.rowMajor(HubTreeSpec.mapSize).filter(fixture.tiles.classAt(0, _) != 0)
      val roots = random.shuffle(network).take(1 + random.nextInt(3)).sorted
      val all = MapContent.rowMajor(HubTreeSpec.mapSize)

      Vector(Hub.Direction.To, Hub.Direction.From).foreach { direction =>
        val reference = fixture.tree(profile = profile, direction = direction, roots = roots)
        val expected = all.map(reference.reach(_))
        val searched = all.map { at =>
          direction match {
            case Hub.Direction.To   => fixture.searched(profile = profile, from = at, to = roots)
            case Hub.Direction.From =>
              roots.flatMap(root => fixture.searched(profile = profile, from = root, to = Vector(at))).minOption
          }
        }
        val tree = fixture.tree(profile = profile, direction = direction, roots = roots)
        random.shuffle(all.indices.toVector).foreach { index =>
          val limit = if (random.nextBoolean()) Long.MaxValue else random.nextInt(3000).toLong
          val found = tree.reach(all(index), limit)
          found.map(_.cost) shouldBe searched(index).filter(_ <= limit)
          found.map(tree.routeOf) shouldBe expected(index).filter(_.cost <= limit).map(reference.routeOf)
          found.foreach { reached =>
            val route = tree.routeOf(reached)
            val (start, end) = if (direction == Hub.Direction.To) (route.head, route.last) else (route.last, route.head)
            start shouldBe all(index)
            roots should contain(end)
            fixture.costOf(profile, route) shouldBe reached.cost
          }
        }
      }
    }
  }
}

object HubTreeSpec {
  val mapSize: MapSize = MapSize(width = 12, height = 8)

  val Walker: Int = 0
  val Cart: Int = 1

  val Street: MovementLayer =
    MovementLayer(name = "test.street", kind = MovementLayer.Kind.Network, classes = Vector("road", "gate", "ramp"))

  val Profiles: Vector[CostProfile] = Vector(
    CostProfile(
      name = "test.walker",
      layers = Vector(
        CostProfile.Layer(
          layer = Street.name,
          weights = Vector(CostProfile.Weight("road", 1), CostProfile.Weight("gate", 4), CostProfile.Weight("ramp", 2)),
          ramps = Vector("ramp")
        )
      ),
      maxStep = 1
    ),
    CostProfile(
      name = "test.cart",
      layers = Vector(CostProfile.Layer(layer = Street.name, weights = Vector(CostProfile.Weight("road", 1))))
    )
  )

  final class Surfaced(typeName: String, movementClass: String)
      extends EntityType(
        name = typeName,
        phase = Phase.Terrain,
        placement = Some(
          Placement(
            variants = Vector(Placement.Variant(footprint = Footprint.rectangle(width = 1, height = 1))),
            surfaces = Vector(Placement.Surface(Street.name, movementClass))
          )
        )
      ) {
    override def update(context: EntityContext.Update): WakeRequest = WakeRequest.Never
  }

  val Symbols: String = "rgp"

  val Types: Vector[Surfaced] = Vector(
    Surfaced(typeName = "test.road", movementClass = "road"),
    Surfaced(typeName = "test.gate", movementClass = "gate"),
    Surfaced(typeName = "test.ramp", movementClass = "ramp")
  )

  def tile(x: Int, y: Int): TileCoordinate = TileCoordinate(x = x, y = y)

  final class Fixture {
    val registry: MovementRegistry = MovementRegistry(
      movementLayers = Seq(Street),
      costProfiles = Profiles,
      moduleTransitions = Seq.empty,
      tileLayers = LayerRegistry(Seq.empty),
      registry = EntityTypeRegistry(Types)
    )
    val store: MapStore = MapStore(MapContent.flat(mapSize), LayerRegistry(Seq.empty))
    val tiles: MovementTiles = MovementTiles(mapStore = store, registry = registry)
    val graph: NetworkGraph = NetworkGraph(size = mapSize, layer = 0, tiles = tiles)
    val search: PathSearch = PathSearch(size = mapSize, registry = registry, tiles = tiles, graphOf = _ => graph)

    def paint(at: TileCoordinate, symbol: Char): Unit = {
      val typeIndex = Symbols.indexOf(symbol)
      tiles.refresh(tile = at, surfaceOf = Option.when(typeIndex >= 0)(typeIndex), transitions = Vector.empty): Unit
    }

    def draw(rows: String*): Unit = {
      rows.zipWithIndex.foreach((row, y) => row.zipWithIndex.foreach((symbol, x) => paint(at = tile(x, y), symbol = symbol)))
      rebuild()
    }

    def set(at: TileCoordinate, symbol: Char): Unit = {
      paint(at = at, symbol = symbol)
      rebuild()
    }

    def raise(at: TileCoordinate, height: Int): Unit = {
      store.setHeight(at, height)
      tiles.heightChanged(at)
    }

    def rebuild(): Unit =
      graph.rebuild(MapContent.rowMajor(mapSize)): Unit

    def tree(profile: Int, direction: Hub.Direction, roots: Vector[TileCoordinate]): HubTree =
      HubTree(
        size = mapSize,
        graph = graph,
        tiles = tiles,
        layer = 0,
        costs = registry.costs(profile)(0),
        direction = direction,
        roots = roots
      )

    def costs(tree: HubTree, at: TileCoordinate*): Vector[Option[Long]] =
      at.toVector.map(tree.reach(_).map(_.cost))

    def route(tree: HubTree, at: TileCoordinate): Vector[TileCoordinate] =
      tree.routeOf(tree.reach(at).getOrElse(throw IllegalStateException(s"Tile [$at] is not reached")))

    def searched(profile: Int, from: TileCoordinate, to: Vector[TileCoordinate]): Option[Long] =
      search.search(
        profile = profile,
        from = PathSearch.Step(layer = 0, tile = from),
        targets = to.map(target => PathSearch.Target(step = PathSearch.Step(layer = 0, tile = target), entity = None)),
        maxCost = Long.MaxValue
      ) match {
        case PathSearch.Result.Found(_, _, cost, _) => Some(cost)
        case PathSearch.Result.NotFound(_)          => None
      }

    def costOf(profile: Int, route: Vector[TileCoordinate]): Long =
      route
        .lazyZip(route.tail)
        .map { (from, to) =>
          require(Math.abs(from.x - to.x) + Math.abs(from.y - to.y) == 1, s"Tiles [$from] and [$to] are not neighbours")
          require(
            tiles.canStep(layer = 0, costs = registry.costs(profile)(0), from = from, to = to),
            s"No step from [$from] to [$to]"
          )
          Movement.Straight.toLong * tiles.weightAt(layer = 0, costs = registry.costs(profile)(0), tile = to)
        }
        .sum
  }
}
