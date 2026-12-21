package io.github.sndnv.owe.simulation

import io.github.sndnv.owe.api.core.FactionId
import io.github.sndnv.owe.api.core.SpaceId
import io.github.sndnv.owe.api.core.Tick
import io.github.sndnv.owe.api.effect.AreaEffect
import io.github.sndnv.owe.api.entity.EntityContext
import io.github.sndnv.owe.api.entity.EntityId
import io.github.sndnv.owe.api.entity.EntityType
import io.github.sndnv.owe.api.entity.Phase
import io.github.sndnv.owe.api.entity.WakeRequest
import io.github.sndnv.owe.api.entity.column.Column
import io.github.sndnv.owe.api.event.EventHandler
import io.github.sndnv.owe.api.input.ActionHandler
import io.github.sndnv.owe.api.input.CoreAction
import io.github.sndnv.owe.api.input.InputAction
import io.github.sndnv.owe.api.input.Outcome
import io.github.sndnv.owe.api.input.Payload
import io.github.sndnv.owe.api.input.PlayerId
import io.github.sndnv.owe.api.input.Rejection
import io.github.sndnv.owe.api.input.Routing
import io.github.sndnv.owe.api.map.Distance
import io.github.sndnv.owe.api.map.Footprint
import io.github.sndnv.owe.api.map.MapSize
import io.github.sndnv.owe.api.map.Orientation
import io.github.sndnv.owe.api.map.TileCoordinate
import io.github.sndnv.owe.api.map.TileLayer
import io.github.sndnv.owe.api.map.TileOffset
import io.github.sndnv.owe.api.map.TileRectangle
import io.github.sndnv.owe.api.module.EngineApi
import io.github.sndnv.owe.api.module.GameModule
import io.github.sndnv.owe.api.module.ModuleId
import io.github.sndnv.owe.api.module.migration.ModuleMigration
import io.github.sndnv.owe.api.movement.CostProfile
import io.github.sndnv.owe.api.movement.MovementLayer
import io.github.sndnv.owe.api.movement.NetworkId
import io.github.sndnv.owe.api.movement.PathingSettings
import io.github.sndnv.owe.api.movement.Transition
import io.github.sndnv.owe.api.placement.Candidate
import io.github.sndnv.owe.api.placement.Condition
import io.github.sndnv.owe.api.placement.Placement
import io.github.sndnv.owe.api.placement.PlacementCondition
import io.github.sndnv.owe.api.placement.PlacementHandler
import io.github.sndnv.owe.api.placement.ProbeResult
import io.github.sndnv.owe.api.placement.UndoSettings
import io.github.sndnv.owe.api.random.RandomPurpose
import io.github.sndnv.owe.api.system.SimulationSystem
import io.github.sndnv.owe.api.system.SystemView
import io.github.sndnv.owe.simulation.map.MapContent
import io.github.sndnv.owe.simulation.movement.NetworkOracle
import io.github.sndnv.owe.simulation.tick.TickObserver
import io.github.sndnv.owe.simulation.tick.TraceEvent
import io.github.sndnv.owe.simulation.tick.TracingSpec
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import scala.collection.immutable.SortedMap
import scala.collection.immutable.SortedSet
import scala.util.Random

class SimulationNetworkSpec extends AnyFlatSpec with Matchers {
  import SimulationNetworkSpec.Observed
  import SimulationNetworkSpec.Streets
  import SimulationNetworkSpec.Trace
  import SimulationNetworkSpec.mapSize

  "A Simulation" should "keep junctions, networks and attachments consistent with brute force and notify exactly the changed entities" in {
    val (_, caches, trace) = scenario(partitions = 2)

    trace.map(_.accepted).count(identity) should be > 40
    trace.map(_.input.size).sum should be > 5
    trace.map(_.notified.size).sum should be > 5
    trace.map(_.ran.size).sum should be > 50
    caches.spaces.head.junctions.size should be > 20
    caches.spaces.head.attachments.count(_._2.nonEmpty) should be > 5
    caches.spaces.head.networks.head.max should be > 1
  }

  it should "give the same results for every partition count" in {
    val results = (1 to 4).map(partitions => scenario(partitions))

    results.distinct.size shouldBe 1
  }

  it should "trace a network change as a wake of exactly the entities it notifies, without changing the results" in {
    val recorder = TracingSpec.Recorder(TracingSpec.everyone(entities = 1024, generations = 32))
    val (state, _, trace) = scenario(partitions = 2, observer = recorder)
    val woken = recorder.events.filter(_._2.reason.contains(TraceEvent.Reason.NetworkChanged))

    state shouldBe scenario(partitions = 2)._1
    woken.size should be > 5
    trace.indices.foreach { tick =>
      woken.filter(_._1 == tick.toLong).map(_._2.entity).distinct.sorted shouldBe trace(tick).notified.sorted
    }
  }

  it should "renumber the members of a network that a batch edit touches without relabelling it" in {
    val module = Streets()
    val roads = Vector((0, 0)) ++ (6 to 20).map(x => (x, 0)) ++ (1 to 4).map(y => (20, y)) ++ (3 to 19).map(x => (x, 4))
    val simulation = create(
      module = module,
      content = MapContent
        .flat(mapSize)
        .copy(structures =
          roads.map((x, y) => SimulationNetworkSpec.structure(entityType = module.Road.name, x = x, y = y)) :+
            SimulationNetworkSpec.structure(entityType = module.House.name, x = 15, y = 1)
        )
    )
    val house = simulation.inspect(SpaceId(0))(_.occupant(TileCoordinate(x = 15, y = 1)))

    simulation.step()
    verify(simulation = simulation, module = module)(house) shouldBe (NetworkId(2), 5)
    submit(simulation, CoreAction.Demolish(TileRectangle(origin = TileCoordinate(x = 0, y = 0), width = 4, height = 5))) shouldBe
      Outcome.Accepted
    verify(simulation = simulation, module = module)(house) shouldBe (NetworkId(1), 5)
    simulation.step()
    simulation.inspect(SpaceId(0)) { view =>
      view.get(module.House.lastRun, house) shouldBe 1L
      view.get(module.House.network, house) shouldBe 1
    }
  }

  it should "check attachments against current classes, planned placements and the candidate's own surfaces" in {
    val module = Streets()
    val simulation = create(module)
    def place(entityType: EntityType, origin: TileCoordinate): EntityId =
      simulation.place(
        space = SpaceId(0),
        entityType = entityType,
        origin = origin,
        orientation = Orientation.Rotated0,
        variant = 0,
        faction = FactionId.Empty,
        wake = WakeRequest.Never
      )(_ => ())
    def probe(action: CoreAction): Option[String] =
      simulation.probe(space = SpaceId(0), player = PlayerId(1), action = action) match {
        case ProbeResult.Rejected(Rejection.Engine.PlacementBlocked(label)) => Some(label)
        case _: ProbeResult.Placing                                         => None
        case other                                                          => fail(s"Unexpected probe result [$other]")
      }
    def single(entityType: EntityType, origin: TileCoordinate): Option[String] =
      probe(CoreAction.Place(entityType = entityType.name, origin = origin, orientation = None))

    single(module.Shop, TileCoordinate(x = 10, y = 10)) shouldBe Some("attached")
    place(module.Road, TileCoordinate(x = 11, y = 10)): Unit
    single(module.Shop, TileCoordinate(x = 10, y = 10)) shouldBe None
    single(module.Shop, TileCoordinate(x = 9, y = 10)) shouldBe Some("attached")
    single(module.Shop, TileCoordinate(x = 12, y = 11)) shouldBe Some("attached")

    place(module.Road, TileCoordinate(x = 20, y = 5)): Unit
    single(module.Kiosk, TileCoordinate(x = 18, y = 5)) shouldBe Some("attached")
    probe(
      CoreAction.PlaceLine(
        entityType = module.Kiosk.name,
        from = TileCoordinate(x = 19, y = 5),
        to = TileCoordinate(x = 15, y = 5),
        routing = Routing.Straight
      )
    ) shouldBe None
    submit(
      simulation,
      CoreAction.PlaceLine(
        entityType = module.Kiosk.name,
        from = TileCoordinate(x = 19, y = 5),
        to = TileCoordinate(x = 15, y = 5),
        routing = Routing.Straight
      )
    ) shouldBe Outcome.Accepted
    val kiosks = simulation.inspect(SpaceId(0)) { view =>
      val found = Vector.newBuilder[EntityId]
      view.foreach(module.Kiosk)(found += _)
      found.result().map(id => view.placementOf(id).origin.x -> view.attachmentsOf(id))
    }
    kiosks.sortBy(_._1) shouldBe (15 to 19).toVector.map(x => x -> Vector(TileCoordinate(x = x + 1, y = 5)))

    single(module.Gatehouse, TileCoordinate(x = 5, y = 20)) shouldBe None
    val gatehouse = place(module.Gatehouse, TileCoordinate(x = 5, y = 20))
    place(module.Road, TileCoordinate(x = 2, y = 0)): Unit
    val edge = place(module.House, TileCoordinate(x = 0, y = 0))
    simulation.inspect(SpaceId(0)) { view =>
      view.attachmentsOf(gatehouse) shouldBe Vector(TileCoordinate(x = 5, y = 20))
      view.networkOf(gatehouse).isEmpty shouldBe false
      view.attachmentsOf(edge) shouldBe Vector.empty
      view.networkOf(edge) shouldBe NetworkId.Empty
    }
  }

  it should "measure attachments over the whole reach of the sources that are on the map" in {
    val module = Streets()
    val simulation = create(module)
    def place(entityType: EntityType, origin: TileCoordinate, orientation: Orientation = Orientation.Rotated0): EntityId =
      simulation.place(
        space = SpaceId(0),
        entityType = entityType,
        origin = origin,
        orientation = orientation,
        variant = 0,
        faction = FactionId.Empty,
        wake = WakeRequest.Never
      )(_ => ())
    def tile(x: Int, y: Int): TileCoordinate = TileCoordinate(x = x, y = y)

    val beacon = place(module.Beacon, tile(0, 20))
    val right = place(entityType = module.House, origin = tile(mapSize.width - 2, 5), orientation = Orientation.Rotated180)
    val bottom = place(entityType = module.House, origin = tile(10, mapSize.height - 2), orientation = Orientation.Rotated270)
    val depot = place(module.Depot, tile(20, 14))
    val roads = Vector(tile(31, 8), tile(21, 13), tile(19, 15), tile(23, 15), tile(21, 17), tile(12, 23))
    roads.foreach(road => place(module.Road, road): Unit)

    simulation.inspect(SpaceId(0)) { view =>
      view.attachmentsOf(right) shouldBe Vector.empty
      view.attachmentsOf(bottom) shouldBe Vector.empty
      view.networkOf(right) shouldBe NetworkId.Empty
      view.attachmentsOf(depot) shouldBe Vector(tile(21, 13), tile(19, 15), tile(23, 15), tile(21, 17))
      view.attachmentsOf(beacon) shouldBe (roads ++ (2 to 8).map(tile(_, 12))).sorted
    }
  }

  it should "read networks only for attached entities of the same space" in {
    val module = Streets()
    val simulation = create(module)
    val elsewhere = simulation.place(
      space = SpaceId(1),
      entityType = module.House,
      origin = TileCoordinate(x = 4, y = 4),
      orientation = Orientation.Rotated0,
      variant = 0,
      faction = FactionId.Empty,
      wake = WakeRequest.Never
    )(_ => ())
    val road = simulation.inspect(SpaceId(0))(_.occupant(TileCoordinate(x = 2, y = 12)))
    val house = simulation.inspect(SpaceId(0))(_.occupant(TileCoordinate(x = 3, y = 13)))

    simulation.inspect(SpaceId(0)) { view =>
      view.networkOf(house) shouldBe NetworkId(1)
      view.attachmentsOf(house) shouldBe (2 to 4).toVector.map(x => TileCoordinate(x = x, y = 12))
      an[IllegalArgumentException] should be thrownBy view.networkOf(road)
      an[IllegalArgumentException] should be thrownBy view.networkOf(elsewhere)
    }
    simulation.inspect(SpaceId(1))(_.networkOf(elsewhere)) shouldBe NetworkId.Empty
  }

  it should "settle networks between map structures for module conditions that read them" in {
    val module = Streets()
    val content = SimulationNetworkSpec.content
    val joined = content.structures :+ SimulationNetworkSpec.structure(entityType = "streets.annex", x = 5, y = 13)
    val detached = content.structures ++ Vector(
      SimulationNetworkSpec.structure(entityType = "streets.house", x = 20, y = 20),
      SimulationNetworkSpec.structure(entityType = "streets.annex", x = 22, y = 20)
    )
    val simulation = create(module = module, content = content.copy(structures = joined))

    simulation.inspect(SpaceId(0))(view => view.typeOf(view.occupant(TileCoordinate(x = 5, y = 13)))) shouldBe module.Annex
    the[IllegalArgumentException] thrownBy create(
      module = module,
      content = content.copy(structures = detached)
    ) should have message
      "Structure [streets.annex] at [22, 20] cannot be placed: [joined]"
  }

  private def scenario(
    partitions: Int,
    observer: TickObserver = TickObserver.Silent
  ): (SimulationState, SimulationCaches, Vector[Trace]) = {
    val module = Streets()
    val simulation = create(module = module, partitions = partitions)
    val random = Random(23L)
    def origin(): TileCoordinate = TileCoordinate(x = random.nextInt(mapSize.width), y = random.nextInt(mapSize.height))
    val trace = (0 until 120).toVector.map { tick =>
      val space = simulation.snapshot().spaces.head
      val due = SortedSet.from(space.wakes.filter(_._2 == Tick(tick.toLong)).map(_._1))
      val pending = SortedSet.from(space.notified)
      val before = verify(simulation = simulation, module = module)
      val action = (tick % 12) match {
        case 0 | 10 =>
          Some(
            CoreAction.PlaceLine(
              entityType = module.Road.name,
              from = origin(),
              to = origin(),
              routing = if (tick % 24 == 0) Routing.Straight else Routing.LShape
            )
          )
        case 1 => Some(CoreAction.Place(entityType = module.Gate.name, origin = origin(), orientation = None))
        case 2 =>
          Some(
            CoreAction.PlaceArea(entityType = module.House.name, area = TileRectangle(origin = origin(), width = 7, height = 5))
          )
        case 3 =>
          Some(
            CoreAction.Place(
              entityType = module.Bridge.name,
              origin = origin(),
              orientation = Some(if (random.nextBoolean()) Orientation.Rotated0 else Orientation.Rotated90)
            )
          )
        case 4 =>
          val start = origin()
          Some(
            CoreAction.PlaceLine(
              entityType = module.Fading.name,
              from = start,
              to = TileCoordinate(x = Math.min(start.x + 4, mapSize.width - 1), y = start.y),
              routing = Routing.Straight
            )
          )
        case 5 => Some(CoreAction.Place(entityType = module.Shop.name, origin = origin(), orientation = None))
        case 6 => Some(CoreAction.Place(entityType = module.Workshop.name, origin = origin(), orientation = None))
        case 7 => Some(CoreAction.Demolish(TileRectangle(origin = origin(), width = 5, height = 4)))
        case 8 => Some(CoreAction.Place(entityType = module.Stairs.name, origin = origin(), orientation = None))
        case 9 => Some(CoreAction.Undo((tick - 2 - 3 * random.nextInt(2)).toLong))
        case _ => Some(CoreAction.Place(entityType = module.Gatehouse.name, origin = origin(), orientation = None))
      }
      val accepted = action.exists(submit(simulation, _) == Outcome.Accepted)
      val afterInput = verify(simulation = simulation, module = module)
      val input = changed(before, afterInput)
      val placed = afterInput.keySet.diff(before.keySet)
      simulation.step(observer)
      val afterStep = verify(simulation = simulation, module = module)
      val notified = simulation.snapshot().spaces.head.notified
      val ran = simulation.inspect(SpaceId(0)) { view =>
        afterStep.keys.toVector.filter { id =>
          val observed = typeOf(view.typeOf(id))
          view.get(observed.lastRun, id) == tick.toLong
        }
      }

      withClue(s"tick [$tick]: ") {
        notified shouldBe changed(afterInput, afterStep)
        ran shouldBe (due ++ pending ++ input ++ placed).toVector.filter(afterStep.contains)
        simulation.inspect(SpaceId(0)) { view =>
          ran.foreach { id =>
            val observed = typeOf(view.typeOf(id))
            view.get(observed.network, id) shouldBe afterInput(id)._1.value
            view.get(observed.reached, id) shouldBe afterInput(id)._2
          }
        }
      }
      if (tick % 30 == 29) {
        Simulation.restore(module = Streets(), state = simulation.snapshot(), settings = settings(1)).caches() shouldBe
          simulation.caches(): Unit
      }
      Trace(accepted = accepted, input = input, notified = notified, ran = ran)
    }
    (simulation.snapshot(), simulation.caches(), trace)
  }

  private def verify(simulation: Simulation, module: Streets): SortedMap[EntityId, (NetworkId, Int)] = {
    val space = simulation.caches().spaces.head
    val classes = space.classes.head
    def classOf(tile: TileCoordinate): Int = classes(tile.y * mapSize.width + tile.x)
    val expected = NetworkOracle.of(
      size = mapSize,
      classOf = classOf,
      passageAt = tile => space.passages.exists((found, transitions) => found == tile && transitions.nonEmpty)
    )
    space.networks shouldBe Vector(expected.networks)
    space.junctions shouldBe expected.junctions.map((tile, links) => (SimulationNetworkSpec.Street.name, tile, links))

    simulation.inspect(SpaceId(0)) { view =>
      val attachments = module.observed.flatMap { observed =>
        val found = Vector.newBuilder[EntityId]
        view.foreach(observed)(found += _)
        found.result().map { id =>
          val placed = view.placementOf(id)
          val shape = observed.placement.getOrElse(fail("Not placeable")).oriented(placed.variant, placed.orientation)
          val sources = (if (shape.access.isEmpty) shape.footprint.offsets else shape.access)
            .map(offset => (placed.origin.x + offset.dx, placed.origin.y + offset.dy))
            .filter((x, y) => x >= 0 && y >= 0 && x < mapSize.width && y < mapSize.height)
            .map((x, y) => TileCoordinate(x = x, y = y))
          val attachment = observed.placement.flatMap(_.attachment).getOrElse(fail("Not attached"))
          val tiles = MapContent
            .rowMajor(mapSize)
            .filter(tile => classOf(tile) != 0 && sources.exists(attachment.metric.between(_, tile) <= attachment.distance))
          val network = NetworkId(tiles.headOption.fold(0)(tile => expected.networks(tile.y * mapSize.width + tile.x)))
          (id, tiles, network)
        }
      }
      val networks = SortedMap.from(attachments.map((id, tiles, network) => id -> (network, tiles.size)))

      space.attachments shouldBe attachments.sortBy(_._1)
      space.members shouldBe attachments
        .filter(_._2.nonEmpty)
        .groupBy(_._3)
        .toVector
        .map { (network, members) =>
          val first =
            MapContent.rowMajor(mapSize).find(tile => expected.networks(tile.y * mapSize.width + tile.x) == network.value)
          (SimulationNetworkSpec.Street.name, first.getOrElse(fail(s"No network [${network.value}]")), members.map(_._1).sorted)
        }
        .sortBy(_._2)
      attachments.foreach { (id, tiles, network) =>
        view.attachmentsOf(id) shouldBe tiles
        view.networkOf(id) shouldBe network
      }
      val everywhere = TileRectangle(origin = TileCoordinate(x = 0, y = 0), width = mapSize.width, height = mapSize.height)
      val corner = TileRectangle(origin = TileCoordinate(x = 0, y = 0), width = 16, height = 12)
      module.observed.foreach { observed =>
        (networks.values.toVector.map(_._1) :+ NetworkId.Empty).distinct.foreach { network =>
          Seq(everywhere, corner).foreach { area =>
            val found = Vector.newBuilder[EntityId]
            view.foreach(entityType = observed, area = area, network = network)(found += _)
            val inArea = Vector.newBuilder[EntityId]
            view.foreach(observed, area)(inArea += _)
            found.result() shouldBe inArea.result().filter(networks(_)._1 == network)
          }
        }
      }
      networks
    }
  }

  private def changed(
    before: SortedMap[EntityId, (NetworkId, Int)],
    after: SortedMap[EntityId, (NetworkId, Int)]
  ): Vector[EntityId] =
    before.keys.toVector.filter(id => after.get(id).exists(_._1 != before(id)._1))

  private def typeOf(entityType: EntityType): Observed =
    entityType match {
      case observed: Observed => observed
      case other              => fail(s"Entity type [${other.name}] is not observed")
    }

  private def submit(simulation: Simulation, action: CoreAction): Outcome =
    simulation
      .submit(
        Seq(
          InputAction(
            tick = simulation.tick,
            player = PlayerId(1),
            sequence = simulation.tick.value,
            space = SpaceId(0),
            payload = Payload.Core(action)
          )
        )
      )
      .head
      .outcome

  private def settings(partitions: Int): SimulationSettings =
    SimulationSettings(partitions = partitions, wheelSize = 8, initialCapacity = 4)

  private def create(module: Streets, partitions: Int = 1, content: MapContent = SimulationNetworkSpec.content): Simulation =
    Simulation.create(
      module = module,
      seed = 3L,
      spaces = Seq(SpaceId(0), SpaceId(1)),
      settings = settings(partitions),
      maps = SortedMap(SpaceId(0) -> content, SpaceId(1) -> MapContent.flat(mapSize))
    )
}

object SimulationNetworkSpec {
  val mapSize: MapSize = MapSize(width = 32, height = 24)

  val Street: MovementLayer =
    MovementLayer(name = "streets.street", kind = MovementLayer.Kind.Network, classes = Vector("road", "gate"))
  val Ground: MovementLayer = MovementLayer(name = "streets.ground", kind = MovementLayer.Kind.Grid, classes = Vector("paved"))
  val Steps: Transition = Transition(name = "streets.steps", from = Street.name, to = Ground.name, cost = 256)

  val content: MapContent = MapContent
    .flat(mapSize)
    .copy(structures =
      (2 to 8).toVector.map(x => structure(entityType = "streets.road", x = x, y = 12)) :+
        structure(entityType = "streets.house", x = 3, y = 13)
    )

  def structure(entityType: String, x: Int, y: Int): MapContent.Structure =
    MapContent.Structure(
      entityType = entityType,
      origin = TileCoordinate(x = x, y = y),
      orientation = Orientation.Rotated0,
      variant = 0,
      faction = FactionId.Empty
    )

  final case class Trace(accepted: Boolean, input: Vector[EntityId], notified: Vector[EntityId], ran: Vector[EntityId])

  def single(width: Int = 1, access: Vector[TileOffset] = Vector.empty): Placement.Variant =
    Placement.Variant(footprint = Footprint.rectangle(width = width, height = 1), access = access)

  class Surfaced(typeName: String, typePlacement: Placement)
      extends EntityType(name = typeName, phase = Phase.Terrain, placement = Some(typePlacement)) {
    override def update(context: EntityContext.Update): WakeRequest = WakeRequest.Never
  }

  class Observed(typeName: String, typePlacement: Placement)
      extends EntityType(name = typeName, phase = Phase.Buildings, placement = Some(typePlacement)) {
    val lastRun: Column.OfLong = longColumn("last-run")
    val network: Column.OfInt = intColumn("network")
    val reached: Column.OfInt = intColumn("reached")

    protected def observe(context: EntityContext.Update): Unit = {
      context.set(lastRun, context.tick.value)
      context.set(network, context.networkOf(context.self).value)
      context.set(reached, context.attachmentsOf(context.self).size)
    }

    override def update(context: EntityContext.Update): WakeRequest = {
      observe(context)
      WakeRequest.Never
    }
  }

  final class Streets extends GameModule {
    private val road = Placement.Surface(Street.name, "road")
    private val attached = Condition.AllOf(Vector(Condition.Attached()))

    object Road extends Surfaced("streets.road", Placement(Vector(single()), surfaces = Vector(road)))

    object Gate
        extends Surfaced("streets.gate", Placement(Vector(single()), surfaces = Vector(Placement.Surface(Street.name, "gate"))))

    object Bridge
        extends Surfaced(
          "streets.bridge",
          Placement(
            variants = Vector(single(width = 3)),
            orientations = Vector(Orientation.Rotated0, Orientation.Rotated90),
            surfaces = Vector(road)
          )
        )

    object Stairs
        extends Surfaced(
          "streets.stairs",
          Placement(
            variants = Vector(single().copy(passages = Vector(Placement.Passage(Steps.name, TileOffset(0, 0))))),
            surfaces = Vector(road, Placement.Surface(Ground.name, "paved"))
          )
        )

    object Fading
        extends EntityType(
          name = "streets.fading",
          phase = Phase.Terrain,
          placement = Some(Placement(Vector(single()), surfaces = Vector(road)))
        ) {
      override def update(context: EntityContext.Update): WakeRequest =
        if (context.tick.value % 4L == 3L) {
          context.despawn()
          WakeRequest.Never
        } else WakeRequest.at(Tick(context.tick.value + 3L - context.tick.value % 4L))
    }

    object House
        extends Observed(
          "streets.house",
          Placement(
            variants = Vector(Placement.Variant(Footprint.rectangle(width = 2, height = 2), access = Vector(TileOffset(-1, 0)))),
            orientations = Orientation.values.toVector,
            attachment = Some(Placement.Attachment(layer = Street.name, distance = 2, metric = Distance.Chebyshev))
          )
        )

    object Shop
        extends Observed(
          "streets.shop",
          Placement(
            variants = Vector(single()),
            conditions = attached,
            attachment = Some(Placement.Attachment(layer = Street.name, distance = 1, metric = Distance.Manhattan))
          )
        )

    object Workshop
        extends Observed(
          "streets.workshop",
          Placement(
            variants = Vector(single(), single(width = 2)),
            attachment = Some(Placement.Attachment(layer = Street.name, distance = 4, metric = Distance.SquaredEuclidean))
          )
        ) {
      override def update(context: EntityContext.Update): WakeRequest = {
        observe(context)
        if (context.tick.value % 2L == 0L) context.grow(1 - context.placementOf(context.self).variant)
        WakeRequest.at(Tick(context.tick.value + 2L - context.tick.value % 2L))
      }
    }

    object Kiosk
        extends Observed(
          "streets.kiosk",
          Placement(
            variants = Vector(single(access = Vector(TileOffset(1, 0)))),
            conditions = attached,
            surfaces = Vector(road),
            attachment = Some(Placement.Attachment(layer = Street.name, distance = 0, metric = Distance.Manhattan))
          )
        )

    object Gatehouse
        extends Observed(
          "streets.gatehouse",
          Placement(
            variants = Vector(single()),
            conditions = attached,
            surfaces = Vector(Placement.Surface(Street.name, "gate")),
            attachment = Some(Placement.Attachment(layer = Street.name, distance = 0, metric = Distance.Chebyshev))
          )
        )

    object Depot
        extends Observed(
          "streets.depot",
          Placement(
            variants = Vector(Placement.Variant(Footprint.rectangle(width = 3, height = 3))),
            attachment = Some(Placement.Attachment(layer = Street.name, distance = 1, metric = Distance.Chebyshev))
          )
        )

    object Beacon
        extends Observed(
          "streets.beacon",
          Placement(
            variants = Vector(single()),
            attachment =
              Some(Placement.Attachment(layer = Street.name, distance = MapSize.MaxDimension, metric = Distance.Chebyshev))
          )
        )

    object Annex
        extends Surfaced(
          "streets.annex",
          Placement(Vector(single()), conditions = Condition.Custom(name = "streets.joined", label = "joined"))
        )

    object Joined extends PlacementCondition {
      override val name: String = "streets.joined"
      override val cost: Condition.Cost = Condition.Cost.Custom

      override def check(view: SystemView, candidate: Candidate, planned: Vector[Candidate]): Boolean = {
        val neighbour = view.occupant(TileCoordinate(x = candidate.origin.x - 1, y = candidate.origin.y))
        !neighbour.isEmpty && view.networkOf(neighbour) != NetworkId.Empty
      }
    }

    val observed: Vector[Observed] = Vector(House, Shop, Workshop, Kiosk, Gatehouse, Depot, Beacon)

    override val id: ModuleId = ModuleId("streets")
    override val apiVersion: Int = EngineApi.Version
    override val schemaVersion: Int = 1
    override val behaviorVersion: Int = 1
    override val entityTypes: Seq[EntityType] = Seq(Road, Gate, Bridge, Stairs, Fading) ++ observed :+ Annex
    override val tileLayers: Seq[TileLayer] = Seq.empty
    override val areaEffects: Seq[AreaEffect] = Seq.empty
    override val movementLayers: Seq[MovementLayer] = Seq(Street, Ground)
    override val costProfiles: Seq[CostProfile] = Seq.empty
    override val transitions: Seq[Transition] = Seq(Steps)
    override val pathingSettings: PathingSettings = PathingSettings.Disabled
    override val placementConditions: Seq[PlacementCondition] = Seq(Joined)
    override val placementHandler: PlacementHandler = PlacementHandler.Free
    override val undoSettings: UndoSettings = UndoSettings(window = 6L, depth = 4)
    override val systems: Seq[SimulationSystem[?]] = Seq.empty
    override val eventHandlers: Seq[EventHandler] = Seq.empty
    override val actionHandlers: Seq[ActionHandler] = Seq.empty
    override val randomPurposes: Seq[RandomPurpose] = Seq.empty
    override val migrations: Seq[ModuleMigration] = Seq.empty

    override def initialize(context: SystemView.Setup): Unit = ()
  }
}
