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
import io.github.sndnv.owe.api.map.Distance
import io.github.sndnv.owe.api.map.Footprint
import io.github.sndnv.owe.api.map.MapSize
import io.github.sndnv.owe.api.map.Orientation
import io.github.sndnv.owe.api.map.TileCoordinate
import io.github.sndnv.owe.api.map.TileLayer
import io.github.sndnv.owe.api.map.TileLayers
import io.github.sndnv.owe.api.map.TileOffset
import io.github.sndnv.owe.api.map.TileRectangle
import io.github.sndnv.owe.api.module.EngineApi
import io.github.sndnv.owe.api.module.GameModule
import io.github.sndnv.owe.api.module.ModuleId
import io.github.sndnv.owe.api.module.migration.ColumnState
import io.github.sndnv.owe.api.module.migration.ModuleMigration
import io.github.sndnv.owe.api.movement.CostProfile
import io.github.sndnv.owe.api.movement.Goal
import io.github.sndnv.owe.api.movement.Location
import io.github.sndnv.owe.api.movement.Movement
import io.github.sndnv.owe.api.movement.MovementLayer
import io.github.sndnv.owe.api.movement.MovementStatus
import io.github.sndnv.owe.api.movement.PathingSettings
import io.github.sndnv.owe.api.movement.Roaming
import io.github.sndnv.owe.api.movement.Transition
import io.github.sndnv.owe.api.placement.Placement
import io.github.sndnv.owe.api.placement.PlacementCondition
import io.github.sndnv.owe.api.placement.PlacementHandler
import io.github.sndnv.owe.api.placement.UndoSettings
import io.github.sndnv.owe.api.random.RandomPurpose
import io.github.sndnv.owe.api.system.SimulationSystem
import io.github.sndnv.owe.api.system.SystemView
import io.github.sndnv.owe.simulation.map.MapContent
import io.github.sndnv.owe.simulation.tick.TraceEvent
import io.github.sndnv.owe.simulation.tick.TracingSpec
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import scala.collection.immutable.SortedMap
import scala.collection.immutable.SortedSet

class SimulationOccupancySpec extends AnyFlatSpec with Matchers {
  import SimulationOccupancySpec.Hauler
  import SimulationOccupancySpec.Kind
  import SimulationOccupancySpec.Porters
  import SimulationOccupancySpec.Spawn
  import SimulationOccupancySpec.Street
  import SimulationOccupancySpec.Yard
  import SimulationOccupancySpec.on

  "A Simulation" should "move occupying walkers one granted tile per tick, so that columns spread out and fast walkers are capped" in {
    val roads = Vector(2, 5, 8, 10).flatMap(y => (1 to 14).map(_ -> y))
    val spawns = Vector(
      Spawn(kind = Kind.Porter, layer = Street, x = 3, y = 2, goal = Some(on(layer = Street, x = 14, y = 2))),
      Spawn(kind = Kind.Porter, layer = Street, x = 2, y = 2, goal = Some(on(layer = Street, x = 13, y = 2))),
      Spawn(kind = Kind.Porter, layer = Street, x = 1, y = 2, goal = Some(on(layer = Street, x = 12, y = 2))),
      Spawn(kind = Kind.Trudger, layer = Street, x = 1, y = 5, goal = Some(on(layer = Street, x = 6, y = 5))),
      Spawn(kind = Kind.Sprinter, layer = Street, x = 1, y = 8, goal = Some(on(layer = Street, x = 9, y = 8))),
      Spawn(kind = Kind.Passer, layer = Street, x = 1, y = 10, goal = Some(on(layer = Street, x = 9, y = 10))),
      Spawn(kind = Kind.Porter, layer = Street, x = 5, y = 10)
    )
    def traces(ordered: Vector[Spawn]): Vector[Vector[Int]] = {
      val simulation = create(Porters(roads = roads, spawns = ordered))
      (0 until 16).toVector.map { _ =>
        simulation.step()
        haulersOf(simulation).map(id => valueOf(simulation)(_.locationOf(id).tile.x))
      }.transpose
    }
    def clamped(value: Int, limit: Int): Int = Math.min(Math.max(value, 0), limit)
    val ticks = (0 until 16).toVector
    val expected = Vector(
      ticks.map(tick => 3 + clamped(value = tick - 1, limit = 11)),
      ticks.map(tick => 2 + clamped(value = tick - 2, limit = 11)),
      ticks.map(tick => 1 + clamped(value = tick - 3, limit = 11)),
      ticks.map(tick => 1 + clamped(value = (tick - 1) / 2, limit = 5)),
      ticks.map(tick => 1 + clamped(value = tick - 1, limit = 8)),
      ticks.map(tick => 1 + clamped(value = tick, limit = 8)),
      ticks.map(_ => 5)
    )

    traces(spawns) shouldBe expected
    traces(spawns.reverse) shouldBe expected.reverse

    val limited = create(Porters(roads = roads, spawns = spawns.take(3), limit = 2))
    (0 until 16).foreach(_ => limited.step())
    outcomeOf(limited) shouldBe Vector(
      (on(layer = Street, x = 14, y = 2), MovementStatus.Arrived, 12L, 0L),
      (on(layer = Street, x = 13, y = 2), MovementStatus.Arrived, 13L, 0L),
      (on(layer = Street, x = 1, y = 2), MovementStatus.Blocked, 0L, 3L)
    )
  }

  it should "grant a tile that several walkers claim at once to the lowest walker ID and block walkers at their limit with a wake" in {
    val roads = (1 to 9).toVector.map(_ -> 2) ++ Vector(5 -> 3, 5 -> 4)
    val climber = Spawn(kind = Kind.Porter, layer = Street, x = 5, y = 4, goal = Some(on(layer = Street, x = 9, y = 2)))
    val walker = Spawn(kind = Kind.Porter, layer = Street, x = 3, y = 2, goal = Some(on(layer = Street, x = 8, y = 2)))
    def outcome(spawns: Vector[Spawn]): Vector[(Location, MovementStatus, Long, Long)] = {
      val simulation = create(Porters(roads = roads, spawns = spawns))
      (0 until 12).foreach(_ => simulation.step())
      outcomeOf(simulation)
    }

    outcome(Vector(climber, walker)) shouldBe Vector(
      (on(layer = Street, x = 9, y = 2), MovementStatus.Arrived, 7L, 0L),
      (on(layer = Street, x = 8, y = 2), MovementStatus.Arrived, 8L, 0L)
    )
    outcome(Vector(walker, climber)) shouldBe Vector(
      (on(layer = Street, x = 8, y = 2), MovementStatus.Arrived, 6L, 0L),
      (on(layer = Street, x = 7, y = 2), MovementStatus.Blocked, 0L, 10L)
    )
  }

  it should "trace the wake of a blocked walker in the tick it is blocked" in {
    val roads = (1 to 9).toVector.map(_ -> 2) ++ Vector(5 -> 3, 5 -> 4)
    val climber = Spawn(kind = Kind.Porter, layer = Street, x = 5, y = 4, goal = Some(on(layer = Street, x = 9, y = 2)))
    val walker = Spawn(kind = Kind.Porter, layer = Street, x = 3, y = 2, goal = Some(on(layer = Street, x = 8, y = 2)))
    val simulation = create(Porters(roads = roads, spawns = Vector(walker, climber)))
    val blocked = haulersOf(simulation)(1)
    val recorder = TracingSpec.Recorder(SortedSet(blocked))
    (0 until 12).foreach(_ => simulation.step(recorder))
    val blockedAt = outcomeOf(simulation)(1)._4

    recorder.events.filter(_._2.reason.contains(TraceEvent.Reason.Blocked)) shouldBe Vector(
      (blockedAt - 1L) -> TraceEvent(entity = blocked, kind = TraceEvent.Kind.Wake, reason = Some(TraceEvent.Reason.Blocked))
    )
  }

  it should "keep occupancy per layer, claim transitions like steps and keep a shared spawn tile until every walker on it left" in {
    val roads = (1 to 12).toVector.map(_ -> 2) ++ (0 to 6).toVector.map(_ -> 6)
    val spawns = Vector(
      Spawn(kind = Kind.Porter, layer = Yard, x = 4, y = 2),
      Spawn(kind = Kind.Porter, layer = Street, x = 1, y = 2, goal = Some(on(layer = Street, x = 6, y = 2))),
      Spawn(kind = Kind.Porter, layer = Street, x = 10, y = 2, goal = Some(on(layer = Yard, x = 8, y = 2))),
      Spawn(kind = Kind.Porter, layer = Street, x = 1, y = 6, goal = Some(on(layer = Street, x = 5, y = 6))),
      Spawn(kind = Kind.Porter, layer = Street, x = 1, y = 6, goal = Some(on(layer = Street, x = 4, y = 6))),
      Spawn(kind = Kind.Porter, layer = Street, x = 0, y = 6, goal = Some(on(layer = Street, x = 1, y = 6)))
    )
    def outcome(spawned: Vector[Spawn]): Vector[(Location, MovementStatus, Long, Long)] = {
      val simulation = create(Porters(roads = roads, stairs = Vector(8 -> 2), spawns = spawned, limit = 5))
      (0 until 12).foreach(_ => simulation.step())
      outcomeOf(simulation)
    }
    val shared = Vector(
      (on(layer = Street, x = 5, y = 6), MovementStatus.Arrived, 5L, 0L),
      (on(layer = Street, x = 4, y = 6), MovementStatus.Arrived, 6L, 0L),
      (on(layer = Street, x = 1, y = 6), MovementStatus.Arrived, 5L, 0L)
    )

    outcome(spawns) shouldBe Vector(
      (on(layer = Yard, x = 4, y = 2), MovementStatus.Idle, 0L, 0L),
      (on(layer = Street, x = 6, y = 2), MovementStatus.Arrived, 6L, 0L),
      (on(layer = Yard, x = 8, y = 2), MovementStatus.Arrived, 4L, 0L)
    ) ++ shared
    outcome(spawns :+ Spawn(kind = Kind.Porter, layer = Yard, x = 8, y = 2)) shouldBe Vector(
      (on(layer = Yard, x = 4, y = 2), MovementStatus.Idle, 0L, 0L),
      (on(layer = Street, x = 6, y = 2), MovementStatus.Arrived, 6L, 0L),
      (on(layer = Street, x = 8, y = 2), MovementStatus.Blocked, 0L, 8L)
    ) ++ shared :+ ((on(layer = Yard, x = 8, y = 2), MovementStatus.Idle, 0L, 0L))
  }

  it should "never let two occupying walkers hold one tile, and stay identical after restores and for every partition count" in {
    val continuous = create(module = bustling(), partitions = 2)
    var restored = create(module = bustling(), partitions = 2)
    var statistics = Map("held" -> 0, "denied" -> 0, "blocked" -> 0, "roaming" -> 0, "shared" -> 0, "passing" -> 0, "died" -> 0)
    def count(key: String): Unit = statistics = statistics.updated(key, statistics(key) + 1)
    var alive = entriesOf(continuous).size

    (0 until 80).foreach { tick =>
      if (tick % 7 == 0) restored = Simulation.restore(module = bustling(), state = restored.snapshot(), settings = settings(3))
      continuous.step()
      restored.step()

      withClue(s"tick [$tick]: ") {
        restored.snapshot() shouldBe continuous.snapshot()
        val entries = entriesOf(continuous).values.toVector
        val (occupying, passing) = entries.partition(entry => haulerOf(continuous, entry.entity).kind.occupies)
        val claimed = occupying.flatMap(entry => entry.location +: Option.when(entry.held)(entry.path(entry.step + 1)).toVector)
        claimed.distinct.size shouldBe claimed.size
        if (occupying.exists(_.held)) count("held")
        if (occupying.exists(_.denied > 0)) count("denied")
        if (occupying.exists(_.status == MovementStatus.Blocked)) count("blocked")
        if (occupying.exists(_.status == MovementStatus.Roaming)) count("roaming")
        if (occupying.exists(entry => entry.shared && entry.status == MovementStatus.Moving)) count("shared")
        if (passing.exists(entry => claimed.contains(entry.location))) count("passing")
        if (entries.size < alive) count("died")
        alive = entries.size
      }
    }

    withClue(s"statistics [$statistics]: ") {
      statistics.values.foreach(_ should be > 0)
    }
    (1 to 4)
      .map { partitions =>
        val simulation = create(module = bustling(), partitions = partitions)
        (0 until 80).foreach(_ => simulation.step())
        simulation.snapshot()
      }
      .distinct
      .size shouldBe 1
  }

  private def bustling(): Porters =
    Porters(
      roads = (Vector(2, 6, 10).flatMap(y => (1 to 22).map(_ -> y)) ++
        Vector(2, 11, 21).flatMap(x => (3 to 9).filter(_ != 6).map(x -> _))).distinct.sorted,
      stairs = Vector(6 -> 2, 16 -> 6, 11 -> 10),
      depots = Vector(4 -> 3, 15 -> 7),
      spawns = Vector(
        Spawn(kind = Kind.Porter, layer = Street, x = 1, y = 2),
        Spawn(kind = Kind.Porter, layer = Street, x = 22, y = 10),
        Spawn(kind = Kind.Porter, layer = Street, x = 11, y = 5),
        Spawn(kind = Kind.Trudger, layer = Street, x = 2, y = 8),
        Spawn(kind = Kind.Trudger, layer = Yard, x = 5, y = 5),
        Spawn(kind = Kind.Sprinter, layer = Street, x = 21, y = 3),
        Spawn(kind = Kind.Sprinter, layer = Yard, x = 18, y = 8),
        Spawn(kind = Kind.Passer, layer = Street, x = 8, y = 6),
        Spawn(kind = Kind.Passer, layer = Yard, x = 12, y = 4),
        Spawn(kind = Kind.Porter, layer = Yard, x = 3, y = 9),
        Spawn(kind = Kind.Porter, layer = Yard, x = 20, y = 1),
        Spawn(kind = Kind.Porter, layer = Street, x = 11, y = 6),
        Spawn(kind = Kind.Porter, layer = Street, x = 14, y = 2),
        Spawn(kind = Kind.Porter, layer = Street, x = 15, y = 2)
      ),
      limit = 2,
      wander = true
    )

  private def haulersOf(simulation: Simulation): Vector[EntityId] =
    valueOf(simulation) { view =>
      val found = Vector.newBuilder[(Int, EntityId)]
      simulation.module.entityTypes.foreach {
        case hauler: Hauler => view.foreach(hauler)(id => found += view.get(hauler.spawn, id) -> id)
        case _              => ()
      }
      found.result().sortBy(_._1).map(_._2)
    }

  private def haulerOf(simulation: Simulation, id: EntityId): Hauler =
    valueOf(simulation)(_.typeOf(id)) match {
      case hauler: Hauler => hauler
      case other          => fail(s"Entity type [${other.name}] does not haul")
    }

  private def outcomeOf(simulation: Simulation): Vector[(Location, MovementStatus, Long, Long)] =
    haulersOf(simulation).map { id =>
      val hauler = haulerOf(simulation, id)
      valueOf(simulation) { view =>
        (view.locationOf(id), view.statusOf(id), view.get(hauler.arrivedAt, id), view.get(hauler.blockedAt, id))
      }
    }

  private def entriesOf(simulation: Simulation): SortedMap[EntityId, SimulationState.MovementEntry] =
    SortedMap.from(
      simulation.snapshot().spaces.head.movement.getOrElse(fail("No movement state")).entries.map(entry => entry.entity -> entry)
    )

  private def valueOf[A](simulation: Simulation)(read: SystemView => A): A =
    simulation.inspect(SpaceId(0))(read)

  private def settings(partitions: Int): SimulationSettings =
    SimulationSettings(partitions = partitions, wheelSize = 8, initialCapacity = 4)

  private def create(module: Porters, partitions: Int = 1): Simulation =
    Simulation.create(
      module = module,
      seed = 17L,
      spaces = Seq(SpaceId(0)),
      settings = settings(partitions),
      maps = SortedMap(SpaceId(0) -> module.content)
    )
}

object SimulationOccupancySpec {
  val mapSize: MapSize = MapSize(width = 24, height = 12)

  object Ground extends TileLayers {
    val terrain: TileLayer.OfInt = intLayer("porters.terrain")
  }

  val Street: MovementLayer = MovementLayer(name = "porters.street", kind = MovementLayer.Kind.Network, classes = Vector("road"))
  val Yard: MovementLayer = MovementLayer(
    name = "porters.yard",
    kind = MovementLayer.Kind.Grid,
    classes = Vector("grass"),
    terrain = Some(Ground.terrain)
  )
  val Stairs: Transition = Transition(name = "porters.stairs", from = Street.name, to = Yard.name, cost = 128)
  val Walking: CostProfile = CostProfile(
    name = "porters.walking",
    layers = Vector(
      CostProfile.Layer(layer = Street.name, weights = Vector(CostProfile.Weight("road", 1))),
      CostProfile.Layer(layer = Yard.name, weights = Vector(CostProfile.Weight("grass", 2)))
    ),
    transitions = Vector(Stairs.name)
  )
  val Errand: RandomPurpose = RandomPurpose("porters.errand")

  val Restarts: Vector[MovementStatus] = Vector(
    MovementStatus.Idle,
    MovementStatus.Arrived,
    MovementStatus.Failed,
    MovementStatus.GoalLost,
    MovementStatus.RoadLost,
    MovementStatus.Blocked
  )

  val Rounds: Roaming = Roaming(
    layer = Street.name,
    shortDistance = 3,
    longDistance = 6,
    longWalk = Roaming.LongWalk.Every(2),
    directions = Roaming.Direction.values.toVector,
    junctionChoice = Roaming.JunctionChoice.Uniform
  )

  def on(layer: MovementLayer, x: Int, y: Int): Location =
    Location(layer = layer.name, tile = TileCoordinate(x = x, y = y))

  val Errands: Vector[Location] = Vector(
    on(layer = Street, x = 1, y = 2),
    on(layer = Street, x = 22, y = 2),
    on(layer = Street, x = 1, y = 10),
    on(layer = Street, x = 22, y = 10),
    on(layer = Street, x = 11, y = 6),
    on(layer = Street, x = 2, y = 6),
    on(layer = Yard, x = 5, y = 5),
    on(layer = Yard, x = 15, y = 3),
    on(layer = Yard, x = 9, y = 8),
    on(layer = Yard, x = 19, y = 9),
    on(layer = Yard, x = 3, y = 11)
  )
  val Gathering: Location = on(layer = Yard, x = 12, y = 8)

  enum Kind(val speed: Int, val occupies: Boolean) {
    case Porter extends Kind(speed = 256, occupies = true)
    case Trudger extends Kind(speed = 128, occupies = true)
    case Sprinter extends Kind(speed = 512, occupies = true)
    case Passer extends Kind(speed = 256, occupies = false)
  }

  final case class Spawn(kind: Kind, layer: MovementLayer, x: Int, y: Int, goal: Option[Location] = None)

  abstract class Hauler(typeName: String, val kind: Kind, limit: Int)
      extends EntityType(
        name = typeName,
        phase = Phase.Walkers,
        movement = Some(
          Movement(
            profile = Walking.name,
            speed = kind.speed,
            occupancy = Option.when(kind.occupies)(Movement.Occupancy(blockedLimit = limit))
          )
        )
      ) {
    val spawn: Column.OfInt = intColumn("spawn")
    val arrivedAt: Column.OfLong = longColumn("arrived-at")
    val blockedAt: Column.OfLong = longColumn("blocked-at")

    protected def proceed(context: EntityContext.Update): Unit

    final override def update(context: EntityContext.Update): WakeRequest = {
      val status = context.statusOf(context.self)
      if (status == MovementStatus.Arrived && context.get(arrivedAt) == 0L) context.set(arrivedAt, context.tick.value)
      if (status == MovementStatus.Blocked && context.get(blockedAt) == 0L) context.set(blockedAt, context.tick.value)
      proceed(context)
      WakeRequest.Never
    }
  }

  abstract class Paving(typeName: String, passages: Vector[Placement.Passage])
      extends EntityType(
        name = typeName,
        phase = Phase.Terrain,
        placement = Some(
          Placement(
            variants = Vector(Placement.Variant(footprint = Footprint.rectangle(width = 1, height = 1), passages = passages)),
            surfaces = Vector(Placement.Surface(Street.name, "road"), Placement.Surface(Yard.name, "grass"))
          )
        )
      ) {
    override def update(context: EntityContext.Update): WakeRequest = WakeRequest.Never
  }

  final class Porters(
    roads: Vector[(Int, Int)],
    stairs: Vector[(Int, Int)] = Vector.empty,
    depots: Vector[(Int, Int)] = Vector.empty,
    spawns: Vector[Spawn] = Vector.empty,
    limit: Int = 3,
    wander: Boolean = false
  ) extends GameModule {
    val content: MapContent = {
      def structures(entityType: String, tiles: Vector[(Int, Int)]): Vector[MapContent.Structure] =
        tiles.map { (x, y) =>
          MapContent.Structure(
            entityType = entityType,
            origin = TileCoordinate(x = x, y = y),
            orientation = Orientation.Rotated0,
            variant = 0,
            faction = FactionId.Empty
          )
        }
      MapContent
        .flat(mapSize)
        .copy(
          layers = Vector(ColumnState.IntValues(Ground.terrain.name, MapContent.rowMajor(mapSize).map(_ => 1))),
          structures = structures(entityType = "porters.road", tiles = roads.filterNot(stairs.contains)) ++
            structures(entityType = "porters.stairs", tiles = stairs) ++
            structures(entityType = "porters.depot", tiles = depots)
        )
    }

    object Road extends Paving(typeName = "porters.road", passages = Vector.empty)

    object StairsTile
        extends Paving(typeName = "porters.stairs", passages = Vector(Placement.Passage(Stairs.name, TileOffset(0, 0))))

    object Depot
        extends EntityType(
          name = "porters.depot",
          phase = Phase.Buildings,
          placement = Some(
            Placement(
              variants = Vector(Placement.Variant(footprint = Footprint.rectangle(width = 1, height = 1))),
              attachment = Some(Placement.Attachment(layer = Street.name, distance = 1, metric = Distance.Manhattan))
            )
          )
        ) {
      override def update(context: EntityContext.Update): WakeRequest = WakeRequest.Never
    }

    object Porter extends Hauler(typeName = "porters.porter", kind = Kind.Porter, limit = limit) {
      override protected def proceed(context: EntityContext.Update): Unit = behave(hauler = this, context = context)
    }

    object Trudger extends Hauler(typeName = "porters.trudger", kind = Kind.Trudger, limit = limit) {
      override protected def proceed(context: EntityContext.Update): Unit = behave(hauler = this, context = context)
    }

    object Sprinter extends Hauler(typeName = "porters.sprinter", kind = Kind.Sprinter, limit = limit) {
      override protected def proceed(context: EntityContext.Update): Unit = behave(hauler = this, context = context)
    }

    object Passer extends Hauler(typeName = "porters.passer", kind = Kind.Passer, limit = limit) {
      override protected def proceed(context: EntityContext.Update): Unit = behave(hauler = this, context = context)
    }

    private def behave(hauler: Hauler, context: EntityContext.Update): Unit =
      if (wander) wandered(context)
      else if (context.statusOf(context.self) == MovementStatus.Idle)
        spawns(context.get(hauler.spawn)).goal.foreach { goal =>
          context.route(goal = Goal.ToTile(layer = goal.layer, tile = goal.tile), priority = 0, shared = false)
        }

    private def wandered(context: EntityContext.Update): Unit =
      if (Restarts.contains(context.statusOf(context.self))) {
        val random = context.random(Errand)
        val standing = context.locationOf(context.self).layer
        random.nextInt(12) match {
          case 0                                => context.despawn()
          case 1 | 2 if standing == Street.name => context.roam(roaming = Rounds, home = depotOf(context), priority = 0)
          case 3 | 4 if standing == Yard.name   =>
            context.route(goal = Goal.ToTile(layer = Gathering.layer, tile = Gathering.tile), priority = 0, shared = true)
          case _ =>
            val target = Errands(random.nextInt(Errands.size))
            context.route(goal = Goal.ToTile(layer = target.layer, tile = target.tile), priority = 0, shared = false)
        }
      }

    private def depotOf(context: EntityContext.Update): EntityId = {
      val found = Vector.newBuilder[EntityId]
      context.foreach(
        Depot,
        TileRectangle(origin = TileCoordinate(x = 0, y = 0), width = mapSize.width, height = mapSize.height)
      )(
        found += _
      )
      found.result().head
    }

    override val id: ModuleId = ModuleId("porters")
    override val apiVersion: Int = EngineApi.Version
    override val schemaVersion: Int = 1
    override val behaviorVersion: Int = 1
    override val entityTypes: Seq[EntityType] = Seq(Road, StairsTile, Depot, Porter, Trudger, Sprinter, Passer)
    override val tileLayers: Seq[TileLayer] = Ground.layers
    override val areaEffects: Seq[AreaEffect] = Seq.empty
    override val movementLayers: Seq[MovementLayer] = Seq(Street, Yard)
    override val costProfiles: Seq[CostProfile] = Seq(Walking)
    override val transitions: Seq[Transition] = Seq(Stairs)
    override val pathingSettings: PathingSettings = PathingSettings(budget = 1 << 20)
    override val placementConditions: Seq[PlacementCondition] = Seq.empty
    override val placementHandler: PlacementHandler = PlacementHandler.Free
    override val undoSettings: UndoSettings = UndoSettings.Disabled
    override val systems: Seq[SimulationSystem[?]] = Seq.empty
    override val eventHandlers: Seq[EventHandler] = Seq.empty
    override val actionHandlers: Seq[ActionHandler] = Seq.empty
    override val randomPurposes: Seq[RandomPurpose] = Seq(Errand)
    override val migrations: Seq[ModuleMigration] = Seq.empty

    override def initialize(context: SystemView.Setup): Unit =
      spawns.zipWithIndex.foreach { (spawn, index) =>
        val hauler = spawn.kind match {
          case Kind.Porter   => Porter
          case Kind.Trudger  => Trudger
          case Kind.Sprinter => Sprinter
          case Kind.Passer   => Passer
        }
        context.spawn(hauler, WakeRequest.at(Tick(0L))) { spawned =>
          spawned.locate(layer = spawn.layer.name, tile = TileCoordinate(x = spawn.x, y = spawn.y))
          spawned.set(hauler.spawn, index)
        }: Unit
      }
  }
}
