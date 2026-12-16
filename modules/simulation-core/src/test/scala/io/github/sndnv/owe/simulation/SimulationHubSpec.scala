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
import io.github.sndnv.owe.api.event.EventHandler
import io.github.sndnv.owe.api.input.ActionHandler
import io.github.sndnv.owe.api.input.CoreAction
import io.github.sndnv.owe.api.input.InputAction
import io.github.sndnv.owe.api.input.Outcome
import io.github.sndnv.owe.api.input.Payload
import io.github.sndnv.owe.api.input.PlayerId
import io.github.sndnv.owe.api.input.Routing
import io.github.sndnv.owe.api.map.Distance
import io.github.sndnv.owe.api.map.Footprint
import io.github.sndnv.owe.api.map.MapSize
import io.github.sndnv.owe.api.map.Orientation
import io.github.sndnv.owe.api.map.TileCoordinate
import io.github.sndnv.owe.api.map.TileLayer
import io.github.sndnv.owe.api.map.TileRectangle
import io.github.sndnv.owe.api.module.EngineApi
import io.github.sndnv.owe.api.module.GameModule
import io.github.sndnv.owe.api.module.ModuleId
import io.github.sndnv.owe.api.module.migration.ModuleMigration
import io.github.sndnv.owe.api.movement.CostProfile
import io.github.sndnv.owe.api.movement.Goal
import io.github.sndnv.owe.api.movement.Hub
import io.github.sndnv.owe.api.movement.Movement
import io.github.sndnv.owe.api.movement.MovementLayer
import io.github.sndnv.owe.api.movement.MovementStatus
import io.github.sndnv.owe.api.movement.PathingSettings
import io.github.sndnv.owe.api.movement.Transition
import io.github.sndnv.owe.api.placement.Placement
import io.github.sndnv.owe.api.placement.PlacementCondition
import io.github.sndnv.owe.api.placement.PlacementHandler
import io.github.sndnv.owe.api.placement.UndoSettings
import io.github.sndnv.owe.api.random.RandomPurpose
import io.github.sndnv.owe.api.system.SimulationSystem
import io.github.sndnv.owe.api.system.SystemStage
import io.github.sndnv.owe.api.system.SystemView
import io.github.sndnv.owe.simulation.map.MapContent
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import scala.collection.immutable.SortedMap
import scala.util.Random

class SimulationHubSpec extends AnyFlatSpec with Matchers {
  import SimulationHubSpec.Misuse
  import SimulationHubSpec.Porters
  import SimulationHubSpec.Road
  import SimulationHubSpec.content
  import SimulationHubSpec.mapSize

  "A Simulation" should "serve hub goals from trees at one expansion per lookup, at the costs A* finds" in {
    val carts = Vector((22, 2), (22, 10), (1, 10))
    def run(hubs: Boolean): (Vector[Vector[MovementStatus]], Vector[(EntityId, Long)]) = {
      val simulation = create(Porters(carts = carts, hubs = hubs, budget = 2))
      val statuses = (0 until 3).toVector.map { _ =>
        simulation.step()
        entriesOf(simulation).values.toVector.map(_.status)
      }
      (statuses, entriesOf(simulation).values.toVector.map(entry => entry.target -> costOf(simulation, entry.path)))
    }
    val (viaHubs, servedViaHubs) = run(hubs = true)
    val (searched, servedBySearch) = run(hubs = false)

    viaHubs shouldBe Vector(
      Vector(MovementStatus.Moving, MovementStatus.Moving, MovementStatus.Waiting),
      Vector.fill(3)(MovementStatus.Moving),
      Vector.fill(3)(MovementStatus.Moving)
    )
    searched shouldBe Vector(
      Vector(MovementStatus.Moving, MovementStatus.Waiting, MovementStatus.Waiting),
      Vector(MovementStatus.Moving, MovementStatus.Moving, MovementStatus.Waiting),
      Vector.fill(3)(MovementStatus.Moving)
    )
    servedViaHubs shouldBe servedBySearch
    servedViaHubs.map(_._2) shouldBe Vector(4864L, 6400L, 3072L)
  }

  it should "declare and remove hubs from update and commit contexts and drop them with their entities" in {
    val simulation = create(Porters(carts = Vector.empty, toggles = SortedMap(1L -> true, 2L -> true, 3L -> false, 4L -> false)))
    def hubsOf(state: SimulationState): Vector[Hub] = state.spaces.head.movement.getOrElse(fail("No movement state")).hubs
    def hub(entity: EntityId, direction: Hub.Direction): Hub =
      Hub(entity = entity, layer = Road.name, profile = SimulationHubSpec.Carting.name, direction = direction)
    val depots = placedOf(simulation, "porters.depot")
    val markets = placedOf(simulation, "porters.market")
    val shops = placedOf(simulation, "porters.shop")
    val declared = (depots.map(hub(_, Hub.Direction.To)) ++ markets.map(hub(_, Hub.Direction.From))).sortBy(_.entity)

    hubsOf(simulation.snapshot()) shouldBe Vector.empty
    simulation.step()
    hubsOf(simulation.snapshot()) shouldBe declared
    simulation.step()
    hubsOf(simulation.snapshot()) shouldBe (declared :+ hub(shops.head, Hub.Direction.To)).sortBy(_.entity)
    simulation.step()
    hubsOf(simulation.snapshot()) shouldBe (declared :+ hub(shops.head, Hub.Direction.To)).sortBy(_.entity)
    simulation.step()
    hubsOf(simulation.snapshot()) shouldBe declared
    submit(simulation, demolish(x = 5, y = 1), demolish(x = 3, y = 3)) shouldBe Vector(Outcome.Accepted, Outcome.Accepted)
    simulation.step()
    hubsOf(simulation.snapshot()) shouldBe declared.filterNot(hub => hub.entity == depots.head || markets.contains(hub.entity))
    Simulation
      .restore(module = Porters(carts = Vector.empty), state = simulation.snapshot(), settings = settings(1))
      .snapshot() shouldBe
      simulation.snapshot()
  }

  it should "reject hubs of entities that do not attach to the layer and hubs with unknown names" in {
    Misuse.values.foreach { misuse =>
      val simulation = create(Porters(carts = Vector((1, 2)), misuse = Some(misuse)))
      withClue(s"misuse [$misuse]: ") {
        an[IllegalArgumentException] should be thrownBy simulation.step()
      }
    }
  }

  it should "route through hubs at the costs A* finds, identically after every restore, while the map and the hubs change" in {
    val continuous = create(roaming(), partitions = 2)
    val random = Random(23L)
    var statistics = Map("to" -> 0, "from" -> 0, "best" -> 0, "toggled" -> 0)
    def count(key: String): Unit = statistics = statistics.updated(key, statistics(key) + 1)

    (0 until 60).foreach { tick =>
      val before = continuous.snapshot()
      val rebuilt = Simulation.restore(module = roaming(), state = before, settings = settings(2))
      val plain = Simulation.restore(module = roaming(), state = stripped(before), settings = settings(2))
      val actions = churnAction(random = random, tick = tick)
      val outcomes = submit(continuous, actions*)
      Vector(rebuilt, plain).foreach(other => submit(other, actions*) shouldBe outcomes)
      Vector(continuous, rebuilt, plain).foreach(_.step())
      val after = continuous.snapshot()

      withClue(s"tick [$tick]: ") {
        rebuilt.snapshot() shouldBe after
        summaryOf(plain) shouldBe summaryOf(continuous)
      }
      val hubs = after.spaces.head.movement.getOrElse(fail("No movement state")).hubs
      val towards = hubs.filter(_.direction == Hub.Direction.To).map(_.entity)
      val outward = hubs.filter(_.direction == Hub.Direction.From).flatMap { hub =>
        continuous.inspect(SpaceId(0))(_.attachmentsOf(hub.entity))
      }
      if (hubs != before.spaces.head.movement.getOrElse(fail("No movement state")).hubs) count("toggled")
      entriesOf(continuous).values.filter(entry => entry.requested.value == tick.toLong && entry.path.nonEmpty).foreach { entry =>
        if (towards.contains(entry.target)) count("to")
        if (outward.contains(tileOf(entry.location))) count("from")
        if (towards.contains(entry.target) && entry.goal.exists(_.isInstanceOf[Goal.BestOf])) count("best")
      }
    }

    statistics.values.foreach(_ should be > 0)
  }

  it should "route through hubs identically for every partition count" in {
    (1 to 4).map(churned).distinct.size shouldBe 1
  }

  private def roaming(): Porters =
    Porters(carts = Vector((3, 2), (1, 2), (22, 10), (12, 8), (8, 6), (20, 2)), roaming = true)

  private def churnAction(random: Random, tick: Int): Vector[CoreAction] = {
    def tile(): TileCoordinate = TileCoordinate(x = random.nextInt(mapSize.width), y = random.nextInt(mapSize.height))
    tick % 4 match {
      case 0 => Vector(CoreAction.PlaceLine(entityType = Road.name, from = tile(), to = tile(), routing = Routing.LShape))
      case 1 => Vector(CoreAction.Demolish(TileRectangle(origin = tile(), width = 1, height = 1)))
      case 2 =>
        Vector(
          CoreAction.Place(
            entityType = Vector("porters.depot", "porters.shop", "porters.market")(random.nextInt(3)),
            origin = tile(),
            orientation = None
          )
        )
      case _ => Vector(CoreAction.Place(entityType = "porters.toll", origin = tile(), orientation = None))
    }
  }

  private def churned(partitions: Int): SimulationState = {
    val simulation = create(module = roaming(), partitions = partitions)
    val random = Random(23L)
    (0 until 60).foreach { tick =>
      submit(simulation, churnAction(random = random, tick = tick)*): Unit
      simulation.step()
    }
    simulation.snapshot()
  }

  private def stripped(state: SimulationState): SimulationState =
    state.copy(spaces = state.spaces.map(space => space.copy(movement = space.movement.map(_.copy(hubs = Vector.empty)))))

  private def summaryOf(simulation: Simulation): Vector[(SimulationState.MovementEntry, Long)] =
    entriesOf(simulation).values.toVector.map { entry =>
      entry.copy(path = entry.path.take(1), versions = Vector.empty) -> costOf(simulation, entry.path)
    }

  private def costOf(simulation: Simulation, path: Vector[Int]): Long =
    path
      .drop(1)
      .map { step =>
        val occupant = simulation.inspect(SpaceId(0))(_.occupant(tileOf(step)))
        simulation.inspect(SpaceId(0))(_.typeOf(occupant).name) match {
          case "porters.road" => 256L
          case "porters.toll" => 768L
          case other          => fail(s"Step [$step] enters a tile of [$other]")
        }
      }
      .sum

  private def tileOf(step: Int): TileCoordinate =
    TileCoordinate(x = step % mapSize.width, y = step / mapSize.width)

  private def placedOf(simulation: Simulation, name: String): Vector[EntityId] =
    simulation.inspect(SpaceId(0)) { view =>
      val found = Vector.newBuilder[EntityId]
      simulation.module.entityTypes.filter(_.name == name).foreach(entityType => view.foreach(entityType)(found += _))
      found.result().sorted
    }

  private def demolish(x: Int, y: Int): CoreAction =
    CoreAction.Demolish(TileRectangle(origin = TileCoordinate(x = x, y = y), width = 1, height = 1))

  private def submit(simulation: Simulation, actions: CoreAction*): Vector[Outcome] =
    simulation
      .submit(actions.zipWithIndex.map { (action, sequence) =>
        InputAction(
          tick = simulation.tick,
          player = PlayerId(1),
          sequence = simulation.tick.value * 16L + sequence,
          space = SpaceId(0),
          payload = Payload.Core(action)
        )
      })
      .map(_.outcome)
      .toVector

  private def settings(partitions: Int): SimulationSettings =
    SimulationSettings(partitions = partitions, wheelSize = 8, initialCapacity = 4)

  private def create(module: Porters, partitions: Int = 1): Simulation =
    Simulation.create(
      module = module,
      seed = 7L,
      spaces = Seq(SpaceId(0)),
      settings = settings(partitions),
      maps = SortedMap(SpaceId(0) -> content)
    )

  private def entriesOf(simulation: Simulation): SortedMap[EntityId, SimulationState.MovementEntry] =
    SortedMap.from(
      simulation.snapshot().spaces.head.movement.getOrElse(fail("No movement state")).entries.map(entry => entry.entity -> entry)
    )
}

object SimulationHubSpec {
  val mapSize: MapSize = MapSize(width = 24, height = 12)

  val Road: MovementLayer =
    MovementLayer(name = "porters.road", kind = MovementLayer.Kind.Network, classes = Vector("road", "toll"))
  val Carting: CostProfile = CostProfile(
    name = "porters.carting",
    layers = Vector(
      CostProfile.Layer(layer = Road.name, weights = Vector(CostProfile.Weight("road", 1), CostProfile.Weight("toll", 3)))
    ),
    maxStep = 1
  )
  val Wander: RandomPurpose = RandomPurpose("porters.wander")

  val content: MapContent = {
    def structure(entityType: String, x: Int, y: Int): MapContent.Structure =
      MapContent.Structure(
        entityType = entityType,
        origin = TileCoordinate(x = x, y = y),
        orientation = Orientation.Rotated0,
        variant = 0,
        faction = FactionId.Empty
      )
    val network = (Vector(2, 6, 10).flatMap(y => (1 to 22).map(x => (x, y))) ++
      Vector(2, 12, 21).flatMap(x => (3 to 9).filter(_ != 6).map(y => (x, y)))).sorted
    MapContent
      .flat(mapSize)
      .copy(
        structures = network.map { (x, y) =>
          structure(entityType = if ((x, y) == (7, 6) || (x, y) == (16, 2)) "porters.toll" else Road.name, x = x, y = y)
        } ++ Vector(
          structure(entityType = "porters.depot", x = 5, y = 1),
          structure(entityType = "porters.depot", x = 17, y = 7),
          structure(entityType = "porters.depot", x = 12, y = 11),
          structure(entityType = "porters.market", x = 3, y = 3),
          structure(entityType = "porters.shop", x = 14, y = 1),
          structure(entityType = "porters.shop", x = 11, y = 5)
        )
      )
  }

  enum Misuse {
    case WalkerHub, UnknownProfile, UnknownLayer, CommitWalker
  }

  abstract class Surface(typeName: String, movementClass: String)
      extends EntityType(
        name = typeName,
        phase = Phase.Terrain,
        placement = Some(
          Placement(
            variants = Vector(Placement.Variant(footprint = Footprint.rectangle(width = 1, height = 1))),
            surfaces = Vector(Placement.Surface(Road.name, movementClass))
          )
        )
      ) {
    override def update(context: EntityContext.Update): WakeRequest = WakeRequest.Never
  }

  abstract class Building(typeName: String, direction: Option[Hub.Direction], hubs: Boolean)
      extends EntityType(
        name = typeName,
        phase = Phase.Buildings,
        placement = Some(
          Placement(
            variants = Vector(Placement.Variant(footprint = Footprint.rectangle(width = 1, height = 1))),
            attachment = Some(Placement.Attachment(layer = Road.name, distance = 1, metric = Distance.Manhattan))
          )
        )
      ) {
    override def update(context: EntityContext.Update): WakeRequest = {
      direction
        .filter(_ => hubs)
        .foreach(found => context.declareHub(layer = Road.name, profile = Carting.name, direction = found))
      WakeRequest.Never
    }
  }

  final class Porters(
    carts: Vector[(Int, Int)],
    roaming: Boolean = false,
    hubs: Boolean = true,
    budget: Int = 1 << 20,
    toggles: SortedMap[Long, Boolean] = SortedMap.empty,
    misuse: Option[Misuse] = None
  ) extends GameModule {
    object RoadTile extends Surface(typeName = Road.name, movementClass = "road")

    object Toll extends Surface(typeName = "porters.toll", movementClass = "toll")

    object Depot extends Building(typeName = "porters.depot", direction = Some(Hub.Direction.To), hubs = hubs)

    object Market extends Building(typeName = "porters.market", direction = Some(Hub.Direction.From), hubs = hubs)

    object Shop extends Building(typeName = "porters.shop", direction = None, hubs = hubs) {
      override def update(context: EntityContext.Update): WakeRequest = {
        context.declareHub(layer = Road.name, profile = Carting.name, direction = Hub.Direction.To)
        context.removeHub(layer = Road.name, profile = Carting.name, direction = Hub.Direction.To)
        WakeRequest.Never
      }
    }

    object Cart
        extends EntityType(
          name = "porters.cart",
          phase = Phase.Walkers,
          movement = Some(Movement(profile = Carting.name, speed = 128))
        ) {
      override def update(context: EntityContext.Update): WakeRequest = {
        misuse.foreach {
          case Misuse.WalkerHub => context.declareHub(layer = Road.name, profile = Carting.name, direction = Hub.Direction.To)
          case Misuse.UnknownProfile =>
            context.removeHub(layer = Road.name, profile = "porters.unknown", direction = Hub.Direction.To)
          case Misuse.UnknownLayer =>
            context.declareHub(layer = "porters.unknown", profile = Carting.name, direction = Hub.Direction.To)
          case Misuse.CommitWalker => ()
        }
        val status = context.statusOf(context.self)
        if (roaming && status != MovementStatus.Waiting && status != MovementStatus.Moving) {
          val random = context.random(Wander)
          val depots = placed(context, Depot)
          val shops = placed(context, Shop)
          val markets = placed(context, Market)
          val goal = random.nextInt(5) match {
            case 0 if depots.nonEmpty => Goal.ToEntity(depots(random.nextInt(depots.size)))
            case 1 if depots.nonEmpty =>
              Goal.BestOf(candidates = depots ++ shops, maxCost = if (random.nextBoolean()) Long.MaxValue else 2048L)
            case 2 if shops.nonEmpty   => Goal.ToEntity(shops(random.nextInt(shops.size)))
            case 3 if markets.nonEmpty => Goal.ToEntity(markets(random.nextInt(markets.size)))
            case _                     =>
              Goal.ToTile(
                layer = Road.name,
                tile = TileCoordinate(x = random.nextInt(mapSize.width), y = random.nextInt(mapSize.height))
              )
          }
          context.route(goal = goal, priority = 0, shared = false)
        } else if (!roaming && context.tick.value == 0L) {
          val found = Vector.newBuilder[EntityId]
          context.foreach(Depot, TileRectangle(origin = TileCoordinate(x = 5, y = 1), width = 1, height = 1))(found += _)
          context.route(goal = Goal.ToEntity(found.result().head), priority = 0, shared = false)
        }
        WakeRequest.Never
      }
    }

    object Ledger
        extends SimulationSystem[Vector[Int]](name = "porters.ledger", stage = SystemStage.End, cadence = 1L, offset = 0L) {
      override def compute(context: SystemView.Compute): Vector[Int] = {
        val random = context.random(Wander)
        Vector.fill(5)(random.nextInt(1 << 16))
      }

      override def commit(context: SystemView.Commit, result: Vector[Int]): Unit = {
        val shops = placed(context, Shop)
        def shopHub(shop: EntityId): Hub =
          Hub(entity = shop, layer = Road.name, profile = Carting.name, direction = Hub.Direction.To)
        toggles.get(context.tick.value).foreach { declare =>
          if (declare) context.declareHub(shopHub(shops.head)) else context.removeHub(shopHub(shops.head))
        }
        if (misuse.contains(Misuse.CommitWalker)) {
          val found = Vector.newBuilder[EntityId]
          context.foreach(Cart)(found += _)
          context.declareHub(
            Hub(entity = found.result().head, layer = Road.name, profile = Carting.name, direction = Hub.Direction.To)
          )
        }
        if (roaming && context.tick.value % 3L == 1L) {
          if (shops.nonEmpty) {
            val hub = shopHub(shops(result(0) % shops.size))
            if (result(1) % 2 == 0) context.declareHub(hub) else context.removeHub(hub)
          }
          context.setHeight(TileCoordinate(x = result(2) % mapSize.width, y = result(3) % mapSize.height), result(1) % 3)
          val leaving = placed(context, Market).flatMap(context.attachmentsOf)
          if (leaving.nonEmpty && context.count(Cart) < 14) {
            context.spawn(Cart, WakeRequest.at(Tick(context.tick.value + 1L))) { spawned =>
              spawned.locate(layer = Road.name, tile = leaving(result(4) % leaving.size))
            }: Unit
          }
        }
      }
    }

    override val id: ModuleId = ModuleId("porters")
    override val apiVersion: Int = EngineApi.Version
    override val schemaVersion: Int = 1
    override val behaviorVersion: Int = 1
    override val entityTypes: Seq[EntityType] = Seq(RoadTile, Toll, Depot, Market, Shop, Cart)
    override val tileLayers: Seq[TileLayer] = Seq.empty
    override val areaEffects: Seq[AreaEffect] = Seq.empty
    override val movementLayers: Seq[MovementLayer] = Seq(Road)
    override val costProfiles: Seq[CostProfile] = Seq(Carting)
    override val transitions: Seq[Transition] = Seq.empty
    override val pathingSettings: PathingSettings = PathingSettings(budget = budget)
    override val placementConditions: Seq[PlacementCondition] = Seq.empty
    override val placementHandler: PlacementHandler = PlacementHandler.Free
    override val undoSettings: UndoSettings = UndoSettings.Disabled
    override val systems: Seq[SimulationSystem[?]] = Seq(Ledger)
    override val eventHandlers: Seq[EventHandler] = Seq.empty
    override val actionHandlers: Seq[ActionHandler] = Seq.empty
    override val randomPurposes: Seq[RandomPurpose] = Seq(Wander)
    override val migrations: Seq[ModuleMigration] = Seq.empty

    override def initialize(context: SystemView.Setup): Unit =
      carts.foreach { (x, y) =>
        context.spawn(Cart, WakeRequest.at(Tick(0L))) { spawned =>
          spawned.locate(layer = Road.name, tile = TileCoordinate(x = x, y = y))
        }: Unit
      }

    private def placed(context: EntityContext, entityType: EntityType): Vector[EntityId] = {
      val found = Vector.newBuilder[EntityId]
      context.foreach(entityType, mapSize.bounds)(found += _)
      found.result().sorted
    }

    private def placed(context: SystemView, entityType: EntityType): Vector[EntityId] = {
      val found = Vector.newBuilder[EntityId]
      context.foreach(entityType)(found += _)
      found.result().sorted
    }
  }
}
