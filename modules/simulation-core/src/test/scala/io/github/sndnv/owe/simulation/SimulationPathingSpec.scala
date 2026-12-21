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
import io.github.sndnv.owe.api.input.Routing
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
import io.github.sndnv.owe.simulation.tick.TickObserver
import io.github.sndnv.owe.simulation.tick.TickStage
import io.github.sndnv.owe.simulation.tick.TraceEvent
import io.github.sndnv.owe.simulation.tick.TracingSpec
import org.scalactic.source.Position
import org.scalatest.Assertion
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import scala.collection.immutable.SortedMap
import scala.collection.immutable.SortedSet
import scala.collection.mutable
import scala.util.Random

class SimulationPathingSpec extends AnyFlatSpec with Matchers {
  import SimulationPathingSpec.Churned
  import SimulationPathingSpec.Couriers
  import SimulationPathingSpec.Field
  import SimulationPathingSpec.Kind
  import SimulationPathingSpec.Member
  import SimulationPathingSpec.Order
  import SimulationPathingSpec.Road
  import SimulationPathingSpec.Spawn
  import SimulationPathingSpec.Stages
  import SimulationPathingSpec.Target
  import SimulationPathingSpec.content
  import SimulationPathingSpec.mapSize

  private val tiles: Int = mapSize.width * mapSize.height

  "A Simulation" should "serve path requests in the pathing stage of their tick and wake the walkers on the next tick" in {
    val simulation = create(
      Couriers(
        spawns = Vector(
          Spawn(kind = Kind.Cart, x = 1, y = 2),
          Spawn(kind = Kind.Courier, x = 2, y = 10),
          Spawn(kind = Kind.Courier, x = 4, y = 4),
          Spawn(kind = Kind.Cart, x = 20, y = 5)
        ),
        orders = Vector(
          Order(tick = 0L, walker = 0, target = Target.Tile(x = 5, y = 2)),
          Order(tick = 0L, walker = 1, target = Target.Depot(0)),
          Order(tick = 0L, walker = 2, target = Target.Depot(0)),
          Order(tick = 0L, walker = 3, target = Target.Tile(x = 10, y = 2)),
          Order(tick = 1L, walker = 0, target = Target.Best(indices = Vector(1, 2), maxCost = Long.MaxValue)),
          Order(tick = 1L, walker = 1, target = Target.Depot(1))
        ),
        closures = Vector(1L -> 1)
      )
    )
    val walkers = walkersOf(simulation)
    val depots = depotsOf(simulation)
    val stages = Stages()

    simulation.step(stages)
    val first = entriesOf(simulation)

    first(walkers(0)) shouldBe SimulationState.MovementEntry(
      entity = walkers(0),
      location = road(x = 1, y = 2),
      status = MovementStatus.Moving,
      goal = Some(Goal.ToTile(layer = Road.name, tile = TileCoordinate(x = 5, y = 2))),
      shared = false,
      priority = 0,
      requested = Tick(0L),
      target = EntityId.Empty,
      path = (1 to 5).toVector.map(x => road(x = x, y = 2)),
      versions = Vector(0 -> versionOf(simulation = simulation, key = 0)),
      step = 0,
      progress = 0,
      walks = 0,
      roam = None,
      held = false,
      denied = 0
    )
    first(walkers(1)).status shouldBe MovementStatus.Moving
    first(walkers(1)).target shouldBe depots(0)
    first(walkers(1)).path.head shouldBe field(x = 2, y = 10)
    first(walkers(1)).path.last shouldBe field(x = 4, y = 4)
    first(walkers(1)).versions shouldBe Vector(2 -> versionOf(simulation = simulation, key = 2))
    (first(walkers(2)).status, first(walkers(2)).target, first(walkers(2)).path) shouldBe
      (MovementStatus.Arrived, depots(0), Vector.empty)
    (first(walkers(3)).status, first(walkers(3)).target, first(walkers(3)).path) shouldBe
      (MovementStatus.Failed, EntityId.Empty, Vector.empty)
    stages.served shouldBe Vector(4)
    simulation.inspect(SpaceId(0)) { view =>
      view.locationOf(walkers(1)) shouldBe Location(layer = Field.name, tile = TileCoordinate(x = 2, y = 10))
      view.statusOf(walkers(2)) shouldBe MovementStatus.Arrived
      view.targetOf(walkers(1)) shouldBe depots(0)
    }

    simulation.step(stages)
    val second = entriesOf(simulation)

    lastRunsOf(simulation = simulation, walkers = walkers.values.toVector) shouldBe Vector(1L, 1L, 1L, 1L)
    second(walkers(0)).goal shouldBe Some(Goal.BestOf(candidates = Vector(depots(1), depots(2)), maxCost = Long.MaxValue))
    second(walkers(0)).target shouldBe depots(2)
    second(walkers(0)).path shouldBe (1 to 6).toVector.map(x => road(x = x, y = 2))
    (second(walkers(1)).status, second(walkers(1)).target, second(walkers(1)).goal) shouldBe
      (MovementStatus.GoalLost, EntityId.Empty, Some(Goal.ToEntity(depots(1))))
    stages.served shouldBe Vector(4, 2)
    depotsOf(simulation) shouldBe Vector(depots(0), depots(2))
  }

  it should "serve queued requests by priority, tick and walker until the budget is used up" in {
    val simulation = create(
      Couriers(
        budget = 1,
        spawns = (0 until 4).toVector.map(x => Spawn(kind = Kind.Courier, x = x, y = 14)),
        orders = Vector(
          Order(tick = 0L, walker = 0, target = Target.Tile(x = 10, y = 14), priority = 1),
          Order(tick = 0L, walker = 1, target = Target.Tile(x = 10, y = 13)),
          Order(tick = 0L, walker = 2, target = Target.Tile(x = 10, y = 12)),
          Order(tick = 1L, walker = 3, target = Target.Tile(x = 10, y = 11)),
          Order(tick = 4L, walker = 1, target = Target.Depot(1)),
          Order(tick = 4L, walker = 2, target = Target.Tile(x = 5, y = 14)),
          Order(tick = 4L, walker = 3, target = Target.Tile(x = 6, y = 14))
        ),
        closures = Vector(4L -> 1)
      )
    )
    val walkers = walkersOf(simulation).values.toVector
    val stages = Stages()
    val statuses = (0 until 6).toVector.map { _ =>
      simulation.step(stages)
      val found = entriesOf(simulation)
      walkers.map(found(_).status)
    }
    val idle = MovementStatus.Idle
    val waiting = MovementStatus.Waiting
    val moving = MovementStatus.Moving
    val lost = MovementStatus.GoalLost

    statuses shouldBe Vector(
      Vector(waiting, moving, waiting, idle),
      Vector(waiting, moving, moving, waiting),
      Vector(waiting, moving, moving, moving),
      Vector(moving, moving, moving, moving),
      Vector(moving, lost, moving, waiting),
      Vector(moving, lost, moving, moving)
    )
    stages.served shouldBe Vector(1, 1, 1, 1, 2, 1)
    lastRunsOf(simulation = simulation, walkers = walkers) shouldBe Vector(4L, 5L, 5L, 4L)
  }

  it should "replace a walker's waiting request and drop the requests of walkers that leave" in {
    val simulation = create(
      Couriers(
        budget = 1,
        spawns = (0 until 4).toVector.map(x => Spawn(kind = Kind.Courier, x = x, y = 14)),
        orders = Vector(
          Order(tick = 0L, walker = 0, target = Target.Tile(x = 10, y = 14)),
          Order(tick = 0L, walker = 1, target = Target.Tile(x = 10, y = 13)),
          Order(tick = 0L, walker = 3, target = Target.Tile(x = 10, y = 10)),
          Order(tick = 1L, walker = 1, target = Target.Tile(x = 12, y = 13), priority = 2),
          Order(tick = 1L, walker = 2, target = Target.Tile(x = 10, y = 12), priority = 1),
          Order(tick = 1L, walker = 3, target = Target.Leave),
          Order(tick = 2L, walker = 0, target = Target.Tile(x = 4, y = 14), priority = 5),
          Order(tick = 2L, walker = 0, target = Target.Tile(x = 5, y = 14), priority = 4)
        )
      )
    )
    val walkers = walkersOf(simulation)
    def queue: Vector[EntityId] = simulation.caches().spaces.head.queue

    simulation.step()
    entriesOf(simulation).values.toVector.map(_.status) shouldBe
      Vector(MovementStatus.Moving, MovementStatus.Waiting, MovementStatus.Idle, MovementStatus.Waiting)
    queue shouldBe Vector(walkers(1), walkers(3))

    simulation.step()
    val replaced = entriesOf(simulation)
    replaced.keys.toVector shouldBe Vector(walkers(0), walkers(1), walkers(2))
    replaced(walkers(2)).status shouldBe MovementStatus.Moving
    (
      replaced(walkers(1)).status,
      replaced(walkers(1)).goal,
      replaced(walkers(1)).priority,
      replaced(walkers(1)).requested
    ) shouldBe
      (
        MovementStatus.Waiting,
        Some(Goal.ToTile(layer = Field.name, tile = TileCoordinate(x = 12, y = 13))),
        2,
        Tick(1L)
      )
    queue shouldBe Vector(walkers(1))

    simulation.step()
    entriesOf(simulation)(walkers(1)).path.last shouldBe field(x = 12, y = 13)
    queue shouldBe Vector(walkers(0))

    simulation.step()
    val last = entriesOf(simulation)(walkers(0))
    (last.status, last.goal, last.priority, last.requested, last.path.last) shouldBe
      (
        MovementStatus.Moving,
        Some(Goal.ToTile(layer = Field.name, tile = TileCoordinate(x = 5, y = 14))),
        4,
        Tick(2L),
        field(x = 5, y = 14)
      )
    queue shouldBe Vector.empty
  }

  it should "store the same results with a small budget as with an unlimited one while the map does not change" in {
    val spawns = Vector(
      Spawn(kind = Kind.Courier, x = 2, y = 10),
      Spawn(kind = Kind.Courier, x = 25, y = 3),
      Spawn(kind = Kind.Courier, x = 14, y = 14),
      Spawn(kind = Kind.Courier, x = 4, y = 4),
      Spawn(kind = Kind.Cart, x = 1, y = 2),
      Spawn(kind = Kind.Cart, x = 12, y = 8),
      Spawn(kind = Kind.Cart, x = 7, y = 2)
    )
    val orders = for {
      tick <- (0 to 2).toVector
      walker <- spawns.indices.toVector
    } yield Order(
      tick = tick.toLong,
      walker = walker,
      target = (tick + walker) % 4 match {
        case 0 => Target.Tile(x = (walker * 7 + tick * 5) % mapSize.width, y = (walker * 3 + tick) % mapSize.height)
        case 1 => Target.Depot((walker + tick) % 3)
        case 2 => Target.Best(indices = Vector(0, 1, 2), maxCost = 4096L)
        case _ => Target.Tile(x = 28, y = 1)
      },
      priority = walker % 3
    )
    def run(budget: Int): (Vector[(EntityId, MovementStatus, EntityId, Vector[Int], Vector[(Int, Long)])], Int) = {
      val simulation = create(Couriers(budget = budget, spawns = spawns, orders = orders))
      val waiting = (0 until 30).map { _ =>
        simulation.step()
        entriesOf(simulation).values.count(_.status == MovementStatus.Waiting)
      }
      val served = entriesOf(simulation).values.toVector.map { entry =>
        (entry.entity, entry.status, entry.target, entry.path, entry.versions)
      }
      (served, waiting.max)
    }
    val (limited, queued) = run(3)
    val (unlimited, unqueued) = run(Int.MaxValue)

    limited shouldBe unlimited
    queued should be > 3
    unqueued shouldBe 0
    limited.map(_._2).distinct should contain allOf (MovementStatus.Moving, MovementStatus.Failed)
  }

  it should "keep the queue in order, wake served walkers and survive restores while walkers come, go and change their minds" in {
    val (state, statistics) = churn(partitions = 2)

    statistics.served.count(_ == MovementStatus.Moving) should be > 20
    statistics.served.count(_ == MovementStatus.Failed) should be > 0
    statistics.served.count(_ == MovementStatus.GoalLost) should be > 0
    statistics.waiting should be > 3
    statistics.walkers should be > 15
    churned(partitions = 2) shouldBe state
  }

  it should "give the same pathing results for every partition count" in {
    (1 to 4).map(partitions => churned(partitions)).distinct.size shouldBe 1
  }

  it should "trace the path requests, served paths and wakes of traced walkers" in {
    val simulation = create(
      Couriers(
        spawns = Vector(
          Spawn(kind = Kind.Cart, x = 1, y = 2),
          Spawn(kind = Kind.Courier, x = 2, y = 10),
          Spawn(kind = Kind.Courier, x = 4, y = 4),
          Spawn(kind = Kind.Cart, x = 20, y = 5),
          Spawn(kind = Kind.Courier, x = 6, y = 12)
        ),
        orders = Vector(
          Order(tick = 0L, walker = 0, target = Target.Tile(x = 5, y = 2)),
          Order(tick = 0L, walker = 1, target = Target.Depot(0)),
          Order(tick = 0L, walker = 2, target = Target.Depot(0)),
          Order(tick = 0L, walker = 3, target = Target.Tile(x = 10, y = 2)),
          Order(tick = 0L, walker = 4, target = Target.Tile(x = 8, y = 12)),
          Order(tick = 1L, walker = 0, target = Target.Best(indices = Vector(1, 2), maxCost = Long.MaxValue)),
          Order(tick = 1L, walker = 1, target = Target.Depot(1))
        ),
        closures = Vector(1L -> 1)
      )
    )
    val walkers = walkersOf(simulation)
    val depots = depotsOf(simulation)
    val recorder = TracingSpec.Recorder(SortedSet.from((0 to 3).map(walkers)))
    def queued(walker: Int, goal: Goal): TraceEvent =
      TraceEvent(entity = walkers(walker), kind = TraceEvent.Kind.PathQueued, detail = goal.toString)
    def timer(walker: Int, tick: Long): TraceEvent =
      TraceEvent(entity = walkers(walker), kind = TraceEvent.Kind.Wake, reason = Some(TraceEvent.Reason.Timer), detail = s"$tick")
    def served(walker: Int, status: MovementStatus, reason: TraceEvent.Reason): Vector[TraceEvent] =
      Vector(
        TraceEvent(entity = walkers(walker), kind = TraceEvent.Kind.PathServed, detail = status.toString),
        TraceEvent(entity = walkers(walker), kind = TraceEvent.Kind.Wake, reason = Some(reason))
      )

    simulation.step(recorder)
    simulation.step(recorder)

    recorder.events shouldBe (
      Vector(
        queued(walker = 0, goal = Goal.ToTile(layer = Road.name, tile = TileCoordinate(x = 5, y = 2))),
        queued(walker = 1, goal = Goal.ToEntity(depots(0))),
        queued(walker = 2, goal = Goal.ToEntity(depots(0))),
        queued(walker = 3, goal = Goal.ToTile(layer = Road.name, tile = TileCoordinate(x = 10, y = 2))),
        timer(walker = 0, tick = 1L),
        timer(walker = 1, tick = 1L)
      ) ++
        served(walker = 0, status = MovementStatus.Moving, reason = TraceEvent.Reason.PathReady) ++
        served(walker = 1, status = MovementStatus.Moving, reason = TraceEvent.Reason.PathReady) ++
        served(walker = 2, status = MovementStatus.Arrived, reason = TraceEvent.Reason.Arrived) ++
        served(walker = 3, status = MovementStatus.Failed, reason = TraceEvent.Reason.Failed)
    ).map(0L -> _) ++ (
      Vector(
        queued(walker = 0, goal = Goal.BestOf(candidates = Vector(depots(1), depots(2)), maxCost = Long.MaxValue)),
        queued(walker = 1, goal = Goal.ToEntity(depots(1)))
      ) ++
        served(walker = 0, status = MovementStatus.Moving, reason = TraceEvent.Reason.PathReady) ++
        served(walker = 1, status = MovementStatus.GoalLost, reason = TraceEvent.Reason.GoalLost)
    ).map(1L -> _)
  }

  it should "trace without changing what walkers do, for every partition count" in {
    (1 to 4).foreach { partitions =>
      val recorder = TracingSpec.Recorder(TracingSpec.everyone(entities = 256))

      churned(partitions = partitions, observer = recorder) shouldBe churned(partitions)
      recorder.events.map(_._2.kind).distinct.size should be > 4
    }
  }

  it should "find walkers by area through their chunks while they move, come, go and are restored, for every partition count" in {
    Seq(1, 3, 4).foreach(partitions => churn(partitions)._2.walkers should be > 15)
  }

  it should "require mobile entities to be located on a known layer inside the map when they are spawned" in {
    def spawned(spawn: Spawn): Simulation = create(Couriers(spawns = Vector(spawn)))

    noException should be thrownBy spawned(Spawn(kind = Kind.Courier, x = 1, y = 2))
    noException should be thrownBy spawned(Spawn(kind = Kind.Beacon, x = 1, y = 2, located = false))
    an[IllegalArgumentException] should be thrownBy spawned(Spawn(kind = Kind.Beacon, x = 1, y = 2))
    an[IllegalArgumentException] should be thrownBy spawned(
      Spawn(kind = Kind.Courier, x = 1, y = 2, layer = Some("couriers.sky"))
    )
    an[IllegalArgumentException] should be thrownBy spawned(Spawn(kind = Kind.Courier, x = 40, y = 2))
    an[IllegalStateException] should be thrownBy spawned(Spawn(kind = Kind.Courier, x = 1, y = 2, located = false))
    an[IllegalStateException] should be thrownBy spawned(Spawn(kind = Kind.Courier, x = 1, y = 2, space = 1))
    an[IllegalStateException] should be thrownBy spawned(Spawn(kind = Kind.Courier, x = 1, y = 2, space = 1, located = false))
  }

  it should "require a pathing budget and known cost profiles for mobile entity types" in {
    noException should be thrownBy create(Couriers(budget = 1))
    an[IllegalArgumentException] should be thrownBy create(Couriers(budget = 0))
    an[IllegalArgumentException] should be thrownBy create(Couriers(courierProfile = "couriers.unknown"))
  }

  it should "reject requests from entities that do not move and requests for unknown, outside or unsuitable goals" in {
    val spawns = Vector(Spawn(kind = Kind.Courier, x = 2, y = 10), Spawn(kind = Kind.Beacon, x = 0, y = 0, located = false))
    val maps = SortedMap(SpaceId(0) -> content, SpaceId(1) -> content)
    val probe = create(module = Couriers(spawns = spawns), maps = maps)
    val beacon = walkersOf(probe)(1)
    val local = depotsOf(probe).head
    val remote = depotsOf(simulation = probe, space = SpaceId(1)).head
    def requesting(walker: Int, target: Target): Simulation =
      create(module = Couriers(spawns = spawns, orders = Vector(Order(tick = 0L, walker = walker, target = target))), maps = maps)
    def rejects(walker: Int, target: Target)(using Position): Assertion =
      an[IllegalArgumentException] should be thrownBy requesting(walker = walker, target = target).step()
    def rejectsGoal(goal: Goal)(using Position): Assertion =
      the[IllegalArgumentException].thrownBy(requesting(walker = 0, target = Target.Raw(goal)).step()).getMessage should
        include("is not a placed or located entity alive in space [0]")

    noException should be thrownBy requesting(walker = 0, target = Target.Raw(Goal.ToEntity(local))).step()
    noException should be thrownBy requesting(walker = 0, target = Target.Raw(Goal.ToEntity(walkersOf(probe)(0)))).step()
    rejects(walker = 1, target = Target.Tile(x = 1, y = 2))
    rejects(walker = 0, target = Target.Raw(Goal.ToTile(layer = "couriers.sky", tile = TileCoordinate(x = 1, y = 1))))
    rejects(walker = 0, target = Target.Raw(Goal.ToTile(layer = Field.name, tile = TileCoordinate(x = 40, y = 1))))
    rejectsGoal(Goal.ToEntity(EntityId(index = 999, generation = 0)))
    rejectsGoal(Goal.ToEntity(beacon))
    rejectsGoal(Goal.ToEntity(remote))
    rejectsGoal(Goal.BestOf(candidates = Vector(local, remote), maxCost = 0L))
  }

  it should "reject movement reads of entities that do not move or are in another space" in {
    val simulation = create(
      module = Couriers(spawns = Vector(Spawn(kind = Kind.Courier, x = 2, y = 10))),
      maps = SortedMap(SpaceId(0) -> content, SpaceId(1) -> content)
    )
    val walker = walkersOf(simulation)(0)
    val depot = depotsOf(simulation).head
    def rejects(space: SpaceId, entity: EntityId)(using Position): Unit =
      simulation.inspect(space) { view =>
        an[IllegalArgumentException] should be thrownBy view.locationOf(entity)
        an[IllegalArgumentException] should be thrownBy view.statusOf(entity)
        an[IllegalArgumentException] should be thrownBy view.targetOf(entity)
        an[IllegalArgumentException] should be thrownBy view.positionOf(entity)
        an[IllegalArgumentException] should be thrownBy view.segmentOf(entity)
      }: Unit

    simulation.inspect(SpaceId(0))(_.statusOf(walker)) shouldBe MovementStatus.Idle
    rejects(space = SpaceId(0), entity = depot)
    rejects(space = SpaceId(1), entity = walker)
  }

  it should "restore walkers only from consistent movement entries" in {
    val module = Couriers(
      budget = 1,
      spawns = (0 until 4).toVector.map(x => Spawn(kind = Kind.Courier, x = x, y = 14)) ++ Vector(
        Spawn(kind = Kind.Beacon, x = 0, y = 0, located = false),
        Spawn(kind = Kind.Beacon, x = 0, y = 0, space = 1, located = false)
      ),
      orders = Vector(
        Order(tick = 0L, walker = 0, target = Target.Tile(x = 10, y = 14)),
        Order(tick = 0L, walker = 1, target = Target.Tile(x = 10, y = 13)),
        Order(tick = 0L, walker = 2, target = Target.Tile(x = 12, y = 12))
      )
    )
    val simulation = create(module)
    simulation.step()
    val state = simulation.snapshot()
    val entries = state.spaces.head.movement.getOrElse(fail("No movement state")).entries
    val idle = entries(3).entity
    val depot = depotsOf(simulation).head
    val beacon = walkersOf(simulation)(4)
    val remote = state.spaces(1).entities.head
    val dead = EntityId(index = 999, generation = 0)
    def edited(edit: Vector[SimulationState.MovementEntry] => Vector[SimulationState.MovementEntry]): SimulationState =
      state.copy(spaces = state.spaces.map { space =>
        space.copy(movement = space.movement.map(found => found.copy(entries = edit(found.entries))))
      })
    def entry(index: Int)(edit: SimulationState.MovementEntry => SimulationState.MovementEntry)(
      found: Vector[SimulationState.MovementEntry]
    ): Vector[SimulationState.MovementEntry] =
      found.updated(index, edit(found(index)))
    def restores(restored: SimulationState)(using Position): Assertion =
      Simulation.restore(module = module, state = restored, settings = settings(1)).snapshot() shouldBe restored
    def rejects(rejected: SimulationState)(using Position): Assertion =
      an[IllegalArgumentException] should be thrownBy Simulation.restore(
        module = module,
        state = rejected,
        settings = settings(1)
      )
    def rejectsWith(rejected: SimulationState, message: String)(using Position): Assertion =
      the[IllegalArgumentException] thrownBy Simulation.restore(
        module = module,
        state = rejected,
        settings = settings(1)
      ) should have message s"requirement failed: $message"
    val outside = Some(Goal.ToTile(layer = Field.name, tile = TileCoordinate(x = 40, y = 1)))

    entries
      .map(_.status) shouldBe Vector(MovementStatus.Moving, MovementStatus.Waiting, MovementStatus.Waiting, MovementStatus.Idle)
    restores(state)
    restores(edited(entry(3)(_.copy(location = 0))))
    restores(edited(entry(3)(_.copy(location = 2 * tiles - 1))))
    restores(edited(entry(1)(_.copy(goal = Some(Goal.ToEntity(dead))))))
    restores(edited(entry(1)(_.copy(goal = Some(Goal.ToEntity(depot))))))
    restores(edited(entry(1)(_.copy(goal = Some(Goal.ToEntity(entries(2).entity))))))
    restores(edited(entry(0)(_.copy(goal = Some(Goal.ToEntity(depot)), target = depot))))
    restores(edited(entry(3)(_.copy(status = MovementStatus.GoalLost, goal = Some(Goal.ToEntity(dead)), target = dead))))
    restores(edited(entry(0)(found => found.copy(versions = found.versions.map((key, _) => key -> 0L)))))
    rejectsWith(
      edited(entry(1)(_.copy(goal = Some(Goal.ToEntity(beacon))))),
      s"Movement entry of entity [${entries(1).entity.value}] has a goal entity that is alive but not a placed or mobile entity of space [0]"
    )
    rejects(edited(entry(1)(_.copy(goal = Some(Goal.ToEntity(remote))))))
    rejects(edited(entry(1)(_.copy(goal = Some(Goal.BestOf(candidates = Vector(depot, remote), maxCost = 0L))))))
    rejectsWith(
      edited(entry(0)(_.copy(goal = Some(Goal.ToEntity(depot))))),
      s"Movement entry of entity [${entries(0).entity.value}] with status [Moving] has an invalid target"
    )
    rejects(edited(entry(0)(_.copy(target = depot))))
    rejects(edited(entry(3)(_.copy(target = depot))))
    rejects(edited(_.take(3)))
    rejects(edited(_.reverse))
    rejects(edited(found => found.head.copy(entity = depot) +: found))
    rejects(edited(entry(3)(_.copy(location = -1))))
    rejects(edited(entry(3)(_.copy(location = 2 * tiles))))
    rejects(edited(entry(0) { found =>
      val path = found.path :+ (found.path.last + 2 * tiles)
      found.copy(path = path, versions = keysOf(path).map(_ -> 1L))
    }))
    rejects(edited(entry(1)(_.copy(goal = None))))
    rejects(edited(entry(3)(_.copy(goal = Some(Goal.ToTile(layer = Field.name, tile = TileCoordinate(x = 1, y = 1)))))))
    rejects(edited(entry(1)(_.copy(goal = Some(Goal.ToTile(layer = "couriers.sky", tile = TileCoordinate(x = 1, y = 1)))))))
    rejects(edited(entry(1)(_.copy(goal = outside))))
    rejects(edited(entry(0)(found => found.copy(path = Vector(found.location)))))
    rejects(edited(entry(0)(found => found.copy(path = found.path.reverse))))
    rejects(edited(entry(1)(found => found.copy(path = Vector(found.location, found.location + 1), versions = Vector(2 -> 1L)))))
    rejects(edited(entry(0)(_.copy(versions = Vector.empty))))
    rejects(edited(entry(0)(found => found.copy(versions = found.versions.map((key, _) => key -> -1L)))))
    rejects(state.copy(spaces = state.spaces.map { space =>
      if (space.space == SpaceId(0))
        space.copy(
          entities = space.entities.filterNot(_ == idle),
          movement = space.movement.map(found => found.copy(entries = found.entries.filterNot(_.entity == idle)))
        )
      else space.copy(entities = (space.entities :+ idle).sorted)
    }))
  }

  private def churning(): Couriers =
    Couriers(
      budget = 6,
      spawns = (0 until 6).toVector.map(index => Spawn(kind = Kind.Courier, x = 1 + 5 * index, y = 13)) ++
        (0 until 3).toVector.map(index => Spawn(kind = Kind.Cart, x = 2 + 4 * index, y = 2)),
      churn = true
    )

  private def churnAction(simulation: Simulation, random: Random, tick: Int): Option[CoreAction] = {
    def tile(): TileCoordinate = TileCoordinate(x = random.nextInt(mapSize.width), y = random.nextInt(mapSize.height))
    tick % 10 match {
      case 2 =>
        Some(CoreAction.PlaceLine(entityType = "couriers.street", from = tile(), to = tile(), routing = Routing.LShape))
      case 5 =>
        depotsOf(simulation).lift(random.nextInt(3)).map { depot =>
          val origin = simulation.inspect(SpaceId(0))(_.placementOf(depot).origin)
          CoreAction.Demolish(TileRectangle(origin = origin, width = 2, height = 2))
        }
      case 8 => Some(CoreAction.Place(entityType = "couriers.depot", origin = tile(), orientation = None))
      case _ => None
    }
  }

  private def churned(partitions: Int, observer: TickObserver = TickObserver.Silent): SimulationState = {
    val simulation = create(module = churning(), partitions = partitions)
    val random = Random(31L)
    (0 until 60).foreach { tick =>
      churnAction(simulation = simulation, random = random, tick = tick).foreach { action =>
        submit(simulation = simulation, action = action, observer = observer): Unit
      }
      simulation.step(observer)
    }
    simulation.snapshot()
  }

  private def churn(partitions: Int): (SimulationState, Churned) = {
    val continuous = create(module = churning(), partitions = partitions)
    var simulation = create(module = churning(), partitions = partitions)
    val random = Random(31L)
    val areas = Random(53L)
    val served = Vector.newBuilder[MovementStatus]
    val seen = mutable.TreeSet.empty[EntityId]
    var waiting = 0
    var woken = Vector.empty[EntityId]

    (0 until 60).foreach { tick =>
      val before = entriesOf(simulation)
      churnAction(simulation = simulation, random = random, tick = tick).foreach { found =>
        submit(simulation, found) shouldBe submit(continuous, found)
      }
      simulation.step()
      continuous.step()
      val after = entriesOf(simulation)
      val key = (entry: SimulationState.MovementEntry) => (entry.priority, entry.requested.value, entry.entity)
      val servedNow = after.values.toVector.filter { entry =>
        entry.status != MovementStatus.Idle && entry.status != MovementStatus.Waiting &&
        (entry.requested.value == tick.toLong || before.get(entry.entity).exists(_.status == MovementStatus.Waiting))
      }
      val waitingNow = after.values.toVector.filter(_.status == MovementStatus.Waiting)
      val layers = simulation.snapshot().spaces.head.movement.getOrElse(fail("No movement state")).layers

      withClue(s"tick [$tick]: ") {
        simulation.snapshot() shouldBe continuous.snapshot()
        lastRunsOf(simulation = simulation, walkers = woken.filter(after.contains)) shouldBe
          woken.filter(after.contains).map(_ => tick.toLong)
        (servedNow ++ waitingNow).sortBy(key).take(servedNow.size) shouldBe servedNow.sortBy(key)
        (servedNow.nonEmpty || waitingNow.isEmpty) shouldBe true
        simulation.caches().spaces.head.queue shouldBe waitingNow.sortBy(key).map(_.entity)
        (0 until 3).foreach { _ =>
          val x = areas.nextInt(mapSize.width)
          val y = areas.nextInt(mapSize.height)
          val area = TileRectangle(
            origin = TileCoordinate(x = x, y = y),
            width = 1 + areas.nextInt(mapSize.width - x),
            height = 1 + areas.nextInt(mapSize.height - y)
          )
          val (found, expected) = walkersIn(
            simulation = simulation,
            area = area,
            located = after.values.toVector.collect {
              case entry
                  if area.contains(
                    TileCoordinate(x = entry.location % tiles % mapSize.width, y = entry.location % tiles / mapSize.width)
                  ) =>
                entry.entity
            }
          )
          found shouldBe expected
        }
        servedNow.filter(_.status == MovementStatus.Moving).foreach { entry =>
          entry.path.head shouldBe entry.location
          entry.versions shouldBe keysOf(entry.path).map { found =>
            found -> layers(found / mapSize.chunkCount).versions(found % mapSize.chunkCount)
          }
        }
      }

      served ++= servedNow.map(_.status)
      seen ++= after.keys
      waiting = Math.max(waiting, waitingNow.size)
      woken = servedNow.map(_.entity)
      if (tick % 7 == 6) {
        val restored = Simulation.restore(module = churning(), state = simulation.snapshot(), settings = settings(partitions))
        restored.caches() shouldBe simulation.caches()
        simulation = restored
      }
    }

    (simulation.snapshot(), Churned(served = served.result(), waiting = waiting, walkers = seen.size))
  }

  private def keysOf(path: Vector[Int]): Vector[Int] =
    path
      .map { step =>
        val position = step % tiles
        (step / tiles) * mapSize.chunkCount + mapSize.chunkIndex(
          TileCoordinate(x = position % mapSize.width, y = position / mapSize.width)
        )
      }
      .distinct
      .sorted

  private def road(x: Int, y: Int): Int = y * mapSize.width + x

  private def field(x: Int, y: Int): Int = tiles + y * mapSize.width + x

  private def versionOf(simulation: Simulation, key: Int): Long =
    simulation
      .snapshot()
      .spaces
      .head
      .movement
      .getOrElse(fail("No movement state"))
      .layers(key / mapSize.chunkCount)
      .versions(key % mapSize.chunkCount)

  private def entriesOf(simulation: Simulation): SortedMap[EntityId, SimulationState.MovementEntry] =
    SortedMap.from(
      simulation.snapshot().spaces.head.movement.getOrElse(fail("No movement state")).entries.map(entry => entry.entity -> entry)
    )

  private def walkersOf(simulation: Simulation): SortedMap[Int, EntityId] =
    simulation.inspect(SpaceId(0)) { view =>
      val found = Vector.newBuilder[(Int, EntityId)]
      simulation.module.entityTypes.collect { case member: Member => member }.foreach { member =>
        view.foreach(member)(id => found += (view.get(member.number, id) -> id))
      }
      SortedMap.from(found.result())
    }

  private def walkersIn(
    simulation: Simulation,
    area: TileRectangle,
    located: Vector[EntityId]
  ): (Vector[(String, EntityId)], Vector[(String, EntityId)]) =
    simulation.inspect(SpaceId(0)) { view =>
      val mobile = simulation.module.entityTypes.filter(_.movement.isDefined).toVector
      val found = mobile.flatMap { entityType =>
        val ids = Vector.newBuilder[EntityId]
        view.foreach(entityType, area)(ids += _)
        ids.result().map(id => (entityType.name, id))
      }
      val expected = mobile.flatMap(entityType => located.filter(view.typeOf(_) eq entityType).map(id => (entityType.name, id)))
      (found, expected)
    }

  private def depotsOf(simulation: Simulation, space: SpaceId = SpaceId(0)): Vector[EntityId] =
    simulation.inspect(space) { view =>
      val found = Vector.newBuilder[EntityId]
      simulation.module.entityTypes.filter(_.name == "couriers.depot").foreach(depot => view.foreach(depot)(found += _))
      found.result()
    }

  private def lastRunsOf(simulation: Simulation, walkers: Vector[EntityId]): Vector[Long] =
    simulation.inspect(SpaceId(0)) { view =>
      walkers.map { walker =>
        view.typeOf(walker) match {
          case member: Member => view.get(member.lastRun, walker)
          case other          => fail(s"Entity [${walker.value}] has the unexpected type [${other.name}]")
        }
      }
    }

  private def submit(simulation: Simulation, action: CoreAction, observer: TickObserver = TickObserver.Silent): Outcome =
    simulation
      .submit(
        inputs = Seq(
          InputAction(
            tick = simulation.tick,
            player = PlayerId(1),
            sequence = simulation.tick.value,
            space = SpaceId(0),
            payload = Payload.Core(action)
          )
        ),
        observer = observer
      )
      .head
      .outcome

  private def settings(partitions: Int): SimulationSettings =
    SimulationSettings(partitions = partitions, wheelSize = 8, initialCapacity = 4)

  private def create(
    module: Couriers,
    partitions: Int = 1,
    maps: SortedMap[SpaceId, MapContent] = SortedMap(SpaceId(0) -> content)
  ): Simulation =
    Simulation.create(
      module = module,
      seed = 7L,
      spaces = Seq(SpaceId(0), SpaceId(1)),
      settings = settings(partitions),
      maps = maps
    )
}

object SimulationPathingSpec {
  val mapSize: MapSize = MapSize(width = 32, height = 16)

  object Ground extends TileLayers {
    val terrain: TileLayer.OfInt = intLayer("couriers.terrain")
  }

  val Road: MovementLayer = MovementLayer(name = "couriers.road", kind = MovementLayer.Kind.Network, classes = Vector("lane"))
  val Field: MovementLayer = MovementLayer(
    name = "couriers.field",
    kind = MovementLayer.Kind.Grid,
    classes = Vector("grass", "rock"),
    terrain = Some(Ground.terrain)
  )
  val Driving: CostProfile = CostProfile(
    name = "couriers.driving",
    layers = Vector(CostProfile.Layer(layer = Road.name, weights = Vector(CostProfile.Weight("lane", 1))))
  )
  val Walking: CostProfile = CostProfile(
    name = "couriers.walking",
    layers = Vector(CostProfile.Layer(layer = Field.name, weights = Vector(CostProfile.Weight("grass", 1))))
  )
  val Wander: RandomPurpose = RandomPurpose("couriers.wander")

  val content: MapContent = {
    def structure(entityType: String, x: Int, y: Int): MapContent.Structure =
      MapContent.Structure(
        entityType = entityType,
        origin = TileCoordinate(x = x, y = y),
        orientation = Orientation.Rotated0,
        variant = 0,
        faction = FactionId.Empty
      )
    MapContent
      .flat(mapSize)
      .copy(
        layers = Vector(
          ColumnState.IntValues(
            "couriers.terrain",
            MapContent.rowMajor(mapSize).map(tile => if (tile.x == 16 && tile.y < 12) 2 else 1)
          )
        ),
        structures = (1 to 12).toVector.map(x => structure(entityType = "couriers.street", x = x, y = 2)) ++
          (3 to 8).toVector.map(y => structure(entityType = "couriers.street", x = 12, y = y)) ++
          Vector(
            structure(entityType = "couriers.depot", x = 5, y = 4),
            structure(entityType = "couriers.depot", x = 20, y = 10),
            structure(entityType = "couriers.depot", x = 9, y = 4)
          )
      )
  }

  enum Kind {
    case Courier, Cart, Beacon
  }

  final case class Spawn(kind: Kind, x: Int, y: Int, space: Int = 0, layer: Option[String] = None, located: Boolean = true)

  sealed trait Target

  object Target {
    final case class Tile(x: Int, y: Int) extends Target
    final case class Depot(index: Int) extends Target
    final case class Best(indices: Vector[Int], maxCost: Long) extends Target
    final case class Raw(goal: Goal) extends Target
    case object Leave extends Target
  }

  final case class Order(tick: Long, walker: Int, target: Target, priority: Int = 0)

  final case class Churned(served: Vector[MovementStatus], waiting: Int, walkers: Int)

  final class Stages extends TickObserver {
    val served: mutable.ArrayBuffer[Int] = mutable.ArrayBuffer.empty

    override def started(space: SpaceId, stage: TickStage): Unit = ()

    override def finished(space: SpaceId, stage: TickStage, count: Int): Unit =
      if (space == SpaceId(0) && stage == TickStage.Pathing) served += count
  }

  abstract class Member(typeName: String, val home: MovementLayer, profile: Option[String])
      extends EntityType(
        name = typeName,
        phase = Phase.Walkers,
        movement = profile.map(found => Movement(profile = found, speed = 1))
      ) {
    val number: Column.OfInt = intColumn("number")
    val lastRun: Column.OfLong = longColumn("last-run")

    protected def act(context: EntityContext.Update): WakeRequest

    final override def update(context: EntityContext.Update): WakeRequest = {
      context.set(lastRun, context.tick.value)
      act(context)
    }
  }

  final class Couriers(
    budget: Int = 1024,
    spawns: Vector[Spawn] = Vector.empty,
    orders: Vector[Order] = Vector.empty,
    closures: Vector[(Long, Int)] = Vector.empty,
    churn: Boolean = false,
    courierProfile: String = Walking.name
  ) extends GameModule {
    object Street
        extends EntityType(
          name = "couriers.street",
          phase = Phase.Terrain,
          placement = Some(
            Placement(
              variants = Vector(Placement.Variant(Footprint.rectangle(width = 1, height = 1))),
              surfaces = Vector(Placement.Surface(Road.name, "lane"), Placement.Surface(Field.name, "grass"))
            )
          )
        ) {
      override def update(context: EntityContext.Update): WakeRequest = WakeRequest.Never
    }

    object Depot
        extends EntityType(
          name = "couriers.depot",
          phase = Phase.Buildings,
          placement = Some(
            Placement(
              variants = Vector(
                Placement.Variant(footprint = Footprint.rectangle(width = 2, height = 2), access = Vector(TileOffset(-1, 0)))
              ),
              attachment = Some(Placement.Attachment(layer = Road.name, distance = 2, metric = Distance.Chebyshev))
            )
          )
        ) {
      override def update(context: EntityContext.Update): WakeRequest =
        if (churn) {
          context.attachmentsOf(context.self).headOption.foreach { tile =>
            context.spawn(Cart, WakeRequest.at(Tick(context.tick.value + 1L))) { spawned =>
              spawned.locate(layer = Road.name, tile = tile)
              spawned.set(Cart.number, -1)
            }
          }
          WakeRequest.at(Tick(context.tick.value + 9L))
        } else WakeRequest.Never
    }

    object Courier extends Member(typeName = "couriers.courier", home = Field, profile = Some(courierProfile)) {
      override protected def act(context: EntityContext.Update): WakeRequest = behave(this, context)
    }

    object Cart extends Member(typeName = "couriers.cart", home = Road, profile = Some(Driving.name)) {
      override protected def act(context: EntityContext.Update): WakeRequest = behave(this, context)
    }

    object Beacon extends Member(typeName = "couriers.beacon", home = Road, profile = None) {
      override protected def act(context: EntityContext.Update): WakeRequest = behave(this, context)
    }

    object Closures
        extends SimulationSystem[Unit](name = "couriers.closures", stage = SystemStage.AfterWalkers, cadence = 1L, offset = 0L) {
      override def compute(context: SystemView.Compute): Unit = ()

      override def commit(context: SystemView.Commit, result: Unit): Unit =
        if (context.space == SpaceId(0)) {
          val depots = Vector.newBuilder[EntityId]
          context.foreach(Depot)(depots += _)
          val open = depots.result()
          closures.filter(_._1 == context.tick.value).foreach((_, index) => context.despawn(open(index)))
        }
    }

    object Dispatch
        extends SimulationSystem[TileCoordinate](name = "couriers.dispatch", stage = SystemStage.End, cadence = 7L, offset = 3L) {
      override def compute(context: SystemView.Compute): TileCoordinate = {
        val random = context.random(Wander)
        TileCoordinate(x = random.nextInt(mapSize.width), y = random.nextInt(mapSize.height))
      }

      override def commit(context: SystemView.Commit, result: TileCoordinate): Unit =
        if (context.mapSize.isDefined) {
          context.spawn(Courier, WakeRequest.at(Tick(context.tick.value + 1L))) { spawned =>
            spawned.locate(layer = Field.name, tile = result)
            spawned.set(Courier.number, -1)
          }: Unit
        }
    }

    override val id: ModuleId = ModuleId("couriers")
    override val apiVersion: Int = EngineApi.Version
    override val schemaVersion: Int = 1
    override val behaviorVersion: Int = 1
    override val entityTypes: Seq[EntityType] = Seq(Street, Depot, Courier, Cart, Beacon)
    override val tileLayers: Seq[TileLayer] = Ground.layers
    override val areaEffects: Seq[AreaEffect] = Seq.empty
    override val movementLayers: Seq[MovementLayer] = Seq(Road, Field)
    override val costProfiles: Seq[CostProfile] = Seq(Driving, Walking)
    override val transitions: Seq[Transition] = Seq.empty
    override val pathingSettings: PathingSettings = PathingSettings(budget = budget)
    override val placementConditions: Seq[PlacementCondition] = Seq.empty
    override val placementHandler: PlacementHandler = PlacementHandler.Free
    override val undoSettings: UndoSettings = UndoSettings.Disabled
    override val systems: Seq[SimulationSystem[?]] = if (churn) Seq(Closures, Dispatch) else Seq(Closures)
    override val eventHandlers: Seq[EventHandler] = Seq.empty
    override val actionHandlers: Seq[ActionHandler] = Seq.empty
    override val randomPurposes: Seq[RandomPurpose] = Seq(Wander)
    override val migrations: Seq[ModuleMigration] = Seq.empty

    override def initialize(context: SystemView.Setup): Unit =
      spawns.zipWithIndex.foreach { (spawn, number) =>
        if (context.space == SpaceId(spawn.space)) {
          val member = spawn.kind match {
            case Kind.Courier => Courier
            case Kind.Cart    => Cart
            case Kind.Beacon  => Beacon
          }
          context.spawn(member, WakeRequest.at(Tick(0L))) { spawned =>
            if (spawn.located)
              spawned.locate(layer = spawn.layer.getOrElse(member.home.name), tile = TileCoordinate(x = spawn.x, y = spawn.y))
            spawned.set(member.number, number)
          }: Unit
        }
      }

    private def behave(member: Member, context: EntityContext.Update): WakeRequest =
      if (churn) wander(member, context) else follow(member, context)

    private def follow(member: Member, context: EntityContext.Update): WakeRequest = {
      val number = context.get(member.number)
      val tick = context.tick.value
      orders.filter(order => order.walker == number && order.tick == tick).foreach { order =>
        def route(goal: Goal): Unit = context.route(goal = goal, priority = order.priority, shared = false)
        order.target match {
          case Target.Tile(x, y)             => route(Goal.ToTile(layer = member.home.name, tile = TileCoordinate(x = x, y = y)))
          case Target.Depot(index)           => route(Goal.ToEntity(depotsOf(context)(index)))
          case Target.Best(indices, maxCost) => route(Goal.BestOf(candidates = indices.map(depotsOf(context)), maxCost = maxCost))
          case Target.Raw(goal)              => route(goal)
          case Target.Leave                  => context.despawn()
        }
      }
      orders.filter(order => order.walker == number && order.tick > tick).map(_.tick).minOption match {
        case Some(next) => WakeRequest.at(Tick(next))
        case None       => WakeRequest.Never
      }
    }

    private def wander(member: Member, context: EntityContext.Update): WakeRequest = {
      val random = context.random(Wander)
      val roll = random.nextInt(10)
      if (roll == 9) {
        context.despawn()
        WakeRequest.Never
      } else {
        val depots = depotsOf(context)
        def goal(): Goal =
          random.nextInt(4) match {
            case 2 if depots.nonEmpty => Goal.ToEntity(depots(random.nextInt(depots.size)))
            case 3 if depots.nonEmpty =>
              val chosen = depots.filter(_ => random.nextBoolean())
              Goal.BestOf(candidates = if (chosen.isEmpty) depots else chosen, maxCost = random.nextInt(8192).toLong)
            case _ =>
              Goal.ToTile(
                layer = member.home.name,
                tile = TileCoordinate(x = random.nextInt(mapSize.width), y = random.nextInt(mapSize.height))
              )
          }
        context.route(goal = goal(), priority = random.nextInt(3), shared = false)
        if (roll == 0) context.route(goal = goal(), priority = random.nextInt(3), shared = false)
        if (roll == 1) WakeRequest.at(Tick(context.tick.value + 2L)) else WakeRequest.Never
      }
    }

    private def depotsOf(context: EntityContext): Vector[EntityId] = {
      val found = Vector.newBuilder[EntityId]
      context.foreach(Depot, mapSize.bounds)(found += _)
      found.result()
    }
  }
}
