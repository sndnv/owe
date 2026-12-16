package io.github.sndnv.owe.simulation.movement

import io.github.sndnv.owe.api.entity.EntityContext
import io.github.sndnv.owe.api.entity.EntityId
import io.github.sndnv.owe.api.entity.EntityType
import io.github.sndnv.owe.api.entity.Phase
import io.github.sndnv.owe.api.entity.WakeRequest
import io.github.sndnv.owe.api.map.Footprint
import io.github.sndnv.owe.api.map.MapSize
import io.github.sndnv.owe.api.map.TileCoordinate
import io.github.sndnv.owe.api.map.TileOffset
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

import scala.util.Random

class PathSearchSpec extends AnyFlatSpec with Matchers {
  import PathSearchSpec.Cart
  import PathSearchSpec.Fixture
  import PathSearchSpec.OnLane
  import PathSearchSpec.OnStreet
  import PathSearchSpec.Rambler
  import PathSearchSpec.Walker
  import PathSearchSpec.entity
  import PathSearchSpec.lane
  import PathSearchSpec.street
  import PathSearchSpec.tile
  import PathSearchSpec.to

  "A PathSearch" should "walk along a road from node to node" in {
    val fixture = Fixture()
    fixture.draw(".......", ".rrrrrr")

    fixture.find(profile = Walker, from = street(1, 1), targets = to(street(6, 1))) shouldBe PathSearch.Result.Found(
      target = None,
      steps = (1 to 6).toVector.map(street(_, 1)),
      cost = 1280L,
      expanded = 2
    )
  }

  it should "start and end inside the same stretch in either direction" in {
    val fixture = Fixture()
    fixture.draw(".........", ".rrrrrrrr")

    fixture.find(profile = Walker, from = street(3, 1), targets = to(street(6, 1))) shouldBe PathSearch.Result.Found(
      target = None,
      steps = (3 to 6).toVector.map(street(_, 1)),
      cost = 768L,
      expanded = 2
    )
    fixture.find(profile = Walker, from = street(6, 1), targets = to(street(3, 1))) shouldBe PathSearch.Result.Found(
      target = None,
      steps = (3 to 6).reverse.toVector.map(street(_, 1)),
      cost = 768L,
      expanded = 2
    )
  }

  it should "weigh the tiles it enters and avoid classes the profile cannot enter" in {
    val fixture = Fixture()
    fixture.draw("rrrgrrr", "r.....r", "rrrrrrr")

    fixture.find(profile = Walker, from = street(0, 0), targets = to(street(6, 0))) match {
      case PathSearch.Result.Found(_, steps, cost, _) =>
        steps shouldBe (0 to 6).toVector.map(street(_, 0))
        cost shouldBe 2304L
      case other => fail(s"Unexpected result [$other]")
    }
    fixture.find(profile = Cart, from = street(0, 0), targets = to(street(6, 0))) match {
      case PathSearch.Result.Found(_, steps, cost, _) =>
        steps shouldBe Vector(street(0, 0), street(0, 1)) ++ (0 to 6).toVector.map(street(_, 2)) ++ Vector(
          street(6, 1),
          street(6, 0)
        )
        cost shouldBe 2560L
      case other => fail(s"Unexpected result [$other]")
    }
  }

  it should "drop steps above the maximum step of the profile unless either tile is a ramp" in {
    val fixture = Fixture()
    fixture.draw("rrrrr")
    fixture.raise(at = tile(2, 0), height = 1)

    fixture.cost(profile = Walker, from = street(0, 0), target = street(4, 0)) shouldBe Some(1024L)
    fixture.find(profile = Cart, from = street(0, 0), targets = to(street(4, 0))) shouldBe PathSearch.Result.NotFound(expanded =
      1
    )

    fixture.raise(at = tile(2, 0), height = 2)

    fixture.find(profile = Walker, from = street(0, 0), targets = to(street(4, 0))) shouldBe PathSearch.Result.NotFound(expanded =
      1
    )

    fixture.set(at = tile(2, 0), symbol = 'p')

    fixture.cost(profile = Walker, from = street(0, 0), target = street(4, 0)) shouldBe Some(1280L)
    fixture.cost(profile = Walker, from = street(4, 0), target = street(0, 0)) shouldBe Some(1280L)
    fixture.cost(profile = Cart, from = street(0, 0), target = street(4, 0)) shouldBe None
  }

  it should "change layers through the transitions its profile lists, in both directions of a transition" in {
    val fixture = Fixture()
    fixture.draw("rdoslll")

    fixture.find(profile = Walker, from = street(0, 0), targets = to(lane(6, 0))) match {
      case PathSearch.Result.Found(_, steps, cost, _) =>
        steps shouldBe (0 to 3).toVector.map(street(_, 0)) ++ (3 to 6).toVector.map(lane(_, 0))
        cost shouldBe 1836L
      case other => fail(s"Unexpected result [$other]")
    }
    fixture.find(profile = Rambler, from = street(0, 0), targets = to(lane(6, 0))) match {
      case PathSearch.Result.Found(_, steps, cost, _) =>
        steps shouldBe Vector(street(0, 0), street(1, 0)) ++ (1 to 6).toVector.map(lane(_, 0))
        cost shouldBe 1636L
      case other => fail(s"Unexpected result [$other]")
    }
    fixture.cost(profile = Rambler, from = lane(6, 0), target = street(0, 0)) shouldBe Some(1636L)
    fixture.cost(profile = Cart, from = street(0, 0), target = lane(6, 0)) shouldBe None
    fixture.cost(profile = Cart, from = street(0, 0), target = lane(3, 0)) shouldBe None
  }

  it should "choose the lowest entity among targets of equal cost and stop above the maximum cost" in {
    val fixture = Fixture()
    fixture.draw("rrrrrrrrr")
    val targets = Vector(
      PathSearch.Target(step = street(1, 0), entity = Some(entity(9))),
      PathSearch.Target(step = street(7, 0), entity = Some(entity(6))),
      PathSearch.Target(step = street(7, 0), entity = Some(entity(4))),
      PathSearch.Target(step = street(8, 0), entity = Some(entity(2)))
    )

    fixture.find(profile = Walker, from = street(4, 0), targets = targets, maxCost = 768L) shouldBe PathSearch.Result.Found(
      target = Some(entity(4)),
      steps = (4 to 7).toVector.map(street(_, 0)),
      cost = 768L,
      expanded = 3
    )
    fixture.find(profile = Walker, from = street(4, 0), targets = targets, maxCost = 767L) shouldBe
      PathSearch.Result.NotFound(expanded = 1)
  }

  it should "find nothing without targets and nothing but its own tile from outside a network" in {
    val fixture = Fixture()
    fixture.draw("rrr")

    fixture.find(profile = Walker, from = street(1, 0), targets = Vector.empty) shouldBe PathSearch.Result.NotFound(expanded = 0)
    fixture.find(profile = Walker, from = street(1, 0), targets = to(street(1, 0))) shouldBe PathSearch.Result.Found(
      target = None,
      steps = Vector(street(1, 0)),
      cost = 0L,
      expanded = 1
    )
    fixture.find(profile = Walker, from = street(5, 5), targets = to(street(0, 0))) shouldBe PathSearch.Result.NotFound(expanded =
      1
    )
  }

  it should "break ties between routes of equal cost by the order of their states" in {
    val fixture = Fixture()
    fixture.draw("rrr", "r.r", "rrr")

    fixture.find(profile = Walker, from = street(0, 0), targets = to(street(2, 2))) shouldBe PathSearch.Result.Found(
      target = None,
      steps = Vector(street(0, 0), street(1, 0), street(2, 0), street(2, 1), street(2, 2)),
      cost = 1024L,
      expanded = 2
    )
  }

  it should "expand states of equal estimates in the order of their states" in {
    val fixture = Fixture()
    fixture.draw("....r....", ".rrrrrrr.", "rr.....rr", ".rrrrrrr.")

    fixture.find(profile = Walker, from = street(4, 3), targets = to(street(4, 1))) shouldBe PathSearch.Result.Found(
      target = None,
      steps = Vector(street(4, 3), street(3, 3), street(2, 3), street(1, 3), street(1, 2)) ++ (1 to 4).toVector.map(street(_, 1)),
      cost = 2048L,
      expanded = 4
    )
  }

  it should "skip states that were reached again at a lower cost before their expansion" in {
    val fixture = Fixture()
    fixture.draw("rrrrrrrrr", "r.......r", "rrrrrrrrrgggr", "....r")

    fixture.find(profile = Walker, from = street(0, 2), targets = to(street(12, 2))) shouldBe PathSearch.Result.Found(
      target = None,
      steps = (0 to 12).toVector.map(street(_, 2)),
      cost = 5376L,
      expanded = 7
    )
  }

  it should "estimate with Manhattan distances for network profiles and octile distances otherwise" in {
    val fixture = Fixture()
    fixture.draw(Vector("..r", "..r", "rrrrrrrrrrr") ++ Vector.fill(8)("..........r")*)
    val steps = (2 to 10).toVector.map(street(_, 2)) ++ (3 to 10).toVector.map(street(10, _))

    fixture.find(profile = Walker, from = street(2, 2), targets = to(street(10, 10))) shouldBe
      PathSearch.Result.Found(target = None, steps = steps, cost = 4096L, expanded = 2)
    fixture.find(profile = Rambler, from = street(2, 2), targets = to(street(10, 10))) shouldBe
      PathSearch.Result.Found(target = None, steps = steps, cost = 4096L, expanded = 4)
  }

  it should "match a brute-force search on random networks" in {
    val fixture = Fixture()
    val random = Random(5L)
    val symbols = ".....rrrrrrrrgpllosd"
    var found = 0
    var crossed = 0

    (0 until 50).foreach { round =>
      (0 until 40).foreach { _ =>
        fixture.paint(at = tile(random.nextInt(16), random.nextInt(10)), symbol = symbols(random.nextInt(symbols.length)))
      }
      (0 until 4).foreach { _ =>
        val height = random.nextInt(10) match {
          case 0     => 2
          case 1 | 2 => 1
          case _     => 0
        }
        fixture.raise(at = tile(random.nextInt(16), random.nextInt(10)), height = height)
      }
      fixture.rebuild()
      val network = for {
        layer <- Vector(OnStreet, OnLane)
        y <- 0 until 10
        x <- 0 until 16
        if fixture.tiles.classAt(layer, tile(x, y)) != 0
      } yield PathSearch.Step(layer = layer, tile = tile(x, y))

      (0 until 20).foreach { query =>
        val profile = random.nextInt(3)
        def step(): PathSearch.Step =
          if (network.nonEmpty && random.nextInt(10) > 0) network(random.nextInt(network.size))
          else PathSearch.Step(layer = random.nextInt(2), tile = tile(random.nextInt(16), random.nextInt(10)))
        val from = step()
        val count = 1 + random.nextInt(3)
        val targets =
          if (count == 1) Vector(PathSearch.Target(step = step(), entity = None))
          else Vector.fill(count)(PathSearch.Target(step = step(), entity = Some(entity(1 + random.nextInt(4)))))
        val maxCost = if (random.nextInt(4) > 0) Long.MaxValue else random.nextInt(8000).toLong
        val result = fixture.find(profile = profile, from = from, targets = targets, maxCost = maxCost)
        val expected = fixture.oracle.search(profile = profile, from = from, targets = targets, maxCost = maxCost)

        withClue(s"round [$round], query [$query]: ") {
          fixture.find(profile = profile, from = from, targets = targets, maxCost = maxCost) shouldBe result
          result match {
            case PathSearch.Result.Found(target, steps, cost, _) =>
              val moves =
                steps.zip(steps.tail).map((first, second) => fixture.oracle.costOf(profile = profile, from = first, to = second))
              expected shouldBe Some(cost -> target)
              steps.head shouldBe from
              targets.filter(_.step == steps.last).flatMap(_.entity).minOption shouldBe target
              moves.filter(_.isEmpty) shouldBe Vector.empty
              moves.flatten.sum shouldBe cost
              found += 1
              if (steps.map(_.layer).distinct.size > 1) crossed += 1
            case PathSearch.Result.NotFound(_) =>
              expected shouldBe None
          }
        }
      }
    }

    found should be > 100
    crossed should be > 5
  }
}

object PathSearchSpec {
  val mapSize: MapSize = MapSize(width = 20, height = 12)

  val OnStreet: Int = 0
  val OnLane: Int = 1

  val Walker: Int = 0
  val Cart: Int = 1
  val Rambler: Int = 2

  val Street: MovementLayer =
    MovementLayer(name = "test.street", kind = MovementLayer.Kind.Network, classes = Vector("road", "gate", "ramp"))
  val Lane: MovementLayer = MovementLayer(name = "test.lane", kind = MovementLayer.Kind.Network, classes = Vector("lane"))
  val Yard: MovementLayer = MovementLayer(name = "test.yard", kind = MovementLayer.Kind.Grid, classes = Vector("paved"))
  val Stairs: Transition = Transition(name = "test.stairs", from = Street.name, to = Lane.name, cost = 300)
  val Ladder: Transition = Transition(name = "test.ladder", from = Lane.name, to = Street.name, cost = 100)

  val Profiles: Vector[CostProfile] = Vector(
    CostProfile(
      name = "test.walker",
      layers = Vector(
        CostProfile.Layer(
          layer = Street.name,
          weights = Vector(CostProfile.Weight("road", 1), CostProfile.Weight("gate", 4), CostProfile.Weight("ramp", 2)),
          ramps = Vector("ramp")
        ),
        CostProfile.Layer(layer = Lane.name, weights = Vector(CostProfile.Weight("lane", 1)))
      ),
      maxStep = 1,
      transitions = Vector(Stairs.name)
    ),
    CostProfile(
      name = "test.cart",
      layers = Vector(CostProfile.Layer(layer = Street.name, weights = Vector(CostProfile.Weight("road", 1)))),
      transitions = Vector(Stairs.name)
    ),
    CostProfile(
      name = "test.rambler",
      layers = Vector(
        CostProfile.Layer(layer = Street.name, weights = Vector(CostProfile.Weight("road", 1))),
        CostProfile.Layer(layer = Lane.name, weights = Vector(CostProfile.Weight("lane", 1))),
        CostProfile.Layer(layer = Yard.name, weights = Vector(CostProfile.Weight("paved", 1)))
      ),
      maxStep = 1,
      transitions = Vector(Stairs.name, Ladder.name)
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

  val Symbols: String = "rgplosd"

  val Types: Vector[Surfaced] = Vector(
    Surfaced(typeName = "test.road", surfaces = Vector(Placement.Surface(Street.name, "road")), passages = Vector.empty),
    Surfaced(typeName = "test.gate", surfaces = Vector(Placement.Surface(Street.name, "gate")), passages = Vector.empty),
    Surfaced(typeName = "test.ramp", surfaces = Vector(Placement.Surface(Street.name, "ramp")), passages = Vector.empty),
    Surfaced(typeName = "test.lane", surfaces = Vector(Placement.Surface(Lane.name, "lane")), passages = Vector.empty),
    Surfaced(
      typeName = "test.overpass",
      surfaces = Vector(Placement.Surface(Street.name, "road"), Placement.Surface(Lane.name, "lane")),
      passages = Vector.empty
    ),
    Surfaced(
      typeName = "test.stairs",
      surfaces = Vector(Placement.Surface(Street.name, "road"), Placement.Surface(Lane.name, "lane")),
      passages = Vector(Placement.Passage(Stairs.name, TileOffset(0, 0)))
    ),
    Surfaced(
      typeName = "test.ladder",
      surfaces = Vector(Placement.Surface(Street.name, "road"), Placement.Surface(Lane.name, "lane")),
      passages = Vector(Placement.Passage(Ladder.name, TileOffset(0, 0)))
    )
  )

  def tile(x: Int, y: Int): TileCoordinate = TileCoordinate(x = x, y = y)

  def street(x: Int, y: Int): PathSearch.Step = PathSearch.Step(layer = OnStreet, tile = tile(x, y))

  def lane(x: Int, y: Int): PathSearch.Step = PathSearch.Step(layer = OnLane, tile = tile(x, y))

  def to(step: PathSearch.Step): Vector[PathSearch.Target] = Vector(PathSearch.Target(step = step, entity = None))

  def entity(value: Long): EntityId = EntityId.fromValue(value)

  final class Fixture {
    val registry: MovementRegistry = MovementRegistry(
      movementLayers = Seq(Street, Lane, Yard),
      costProfiles = Profiles,
      moduleTransitions = Seq(Stairs, Ladder),
      tileLayers = LayerRegistry(Seq.empty),
      registry = EntityTypeRegistry(Types)
    )
    val store: MapStore = MapStore(MapContent.flat(mapSize), LayerRegistry(Seq.empty))
    val tiles: MovementTiles = MovementTiles(mapStore = store, registry = registry)
    val graphs: Vector[NetworkGraph] =
      Vector(OnStreet, OnLane).map(layer => NetworkGraph(size = mapSize, layer = layer, tiles = tiles))
    val search: PathSearch = PathSearch(size = mapSize, registry = registry, tiles = tiles, graphOf = graphs(_))
    val oracle: SearchOracle = SearchOracle(size = mapSize, registry = registry, tiles = tiles)

    def paint(at: TileCoordinate, symbol: Char): Unit = {
      val typeIndex = Symbols.indexOf(symbol)
      tiles.refresh(
        tile = at,
        surfaceOf = Option.when(typeIndex >= 0)(typeIndex),
        transitions =
          Types.lift(typeIndex).toVector.flatMap(_.placement.toVector.flatMap(_.variants.head.passages)).map { passage =>
            registry.transitionOf(name = passage.transition, user = "test")
          }
      ): Unit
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
      graphs.foreach(_.rebuild(MapContent.rowMajor(mapSize)): Unit)

    def find(
      profile: Int,
      from: PathSearch.Step,
      targets: Vector[PathSearch.Target],
      maxCost: Long = Long.MaxValue
    ): PathSearch.Result =
      search.search(profile = profile, from = from, targets = targets, maxCost = maxCost)

    def cost(profile: Int, from: PathSearch.Step, target: PathSearch.Step): Option[Long] =
      find(profile = profile, from = from, targets = to(target)) match {
        case PathSearch.Result.Found(_, _, found, _) => Some(found)
        case PathSearch.Result.NotFound(_)           => None
      }
  }
}
