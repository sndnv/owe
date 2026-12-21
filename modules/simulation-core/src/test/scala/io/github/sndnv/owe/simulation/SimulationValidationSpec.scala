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
import io.github.sndnv.owe.api.entity.column.ColumnWriter
import io.github.sndnv.owe.api.event.EventHandler
import io.github.sndnv.owe.api.input.ActionHandler
import io.github.sndnv.owe.api.input.CoreAction
import io.github.sndnv.owe.api.input.InputAction
import io.github.sndnv.owe.api.input.Outcome
import io.github.sndnv.owe.api.input.Payload
import io.github.sndnv.owe.api.input.PlayerId
import io.github.sndnv.owe.api.input.Routing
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
import io.github.sndnv.owe.simulation.tick.TraceEvent
import io.github.sndnv.owe.simulation.tick.TracingSpec
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import scala.collection.immutable.SortedMap
import scala.collection.immutable.SortedSet
import scala.util.Random

class SimulationValidationSpec extends AnyFlatSpec with Matchers {
  import SimulationValidationSpec.Field
  import SimulationValidationSpec.Kind
  import SimulationValidationSpec.Lane
  import SimulationValidationSpec.Spawn
  import SimulationValidationSpec.Target
  import SimulationValidationSpec.Warden
  import SimulationValidationSpec.Wardens
  import SimulationValidationSpec.content
  import SimulationValidationSpec.field
  import SimulationValidationSpec.lane
  import SimulationValidationSpec.mapSize
  import SimulationValidationSpec.tiles

  "A Simulation" should "keep a stale path that is still valid and replan from the walker's tile when a step ahead became invalid" in {
    val simulation = create(
      Wardens(
        Vector(
          Spawn(kind = Kind.Walker, layer = Field, x = 2, y = 8, orders = Vector(0L -> Target.Tile(layer = Field, x = 12, y = 8)))
        )
      )
    )
    val walker = wardensOf(simulation)(0)
    def entry: SimulationState.MovementEntry = entriesOf(simulation)(walker)

    simulation.step()
    val served = entry
    steps(simulation = simulation, until = 3, inputs = Map(3L -> Vector(place(name = "wardens.hut", x = 6, y = 4))))
    entry.versions shouldBe served.versions
    currentVersions(simulation, entry) should not be entry.versions

    simulation.step()
    (entry.location, entry.path, entry.status) shouldBe (field(x = 3, y = 8), served.path, MovementStatus.Moving)
    entry.versions shouldBe currentVersions(simulation, entry)

    steps(simulation = simulation, until = 7, inputs = Map(5L -> Vector(place(name = "wardens.hut", x = 8, y = 8))))
    (entry.path, entry.status) shouldBe (served.path, MovementStatus.Moving)

    simulation.step()
    (entry.status, entry.requested, entry.location, entry.path.head, entry.path.last) shouldBe
      (MovementStatus.Moving, Tick(8L), field(x = 4, y = 8), field(x = 4, y = 8), field(x = 12, y = 8))
    entry.path should not contain field(x = 8, y = 8)
    lastRunOf(simulation, walker) shouldBe 1L
    simulation.step()
    lastRunOf(simulation, walker) shouldBe 9L
  }

  it should "replan when a transition on the way is gone and fail a cart whose lane is cut by a gate" in {
    val walking = create(
      Wardens(
        Vector(
          Spawn(kind = Kind.Walker, layer = Field, x = 2, y = 6, orders = Vector(0L -> Target.Tile(layer = Lane, x = 10, y = 2)))
        )
      )
    )
    val walker = wardensOf(walking)(0)
    walking.step()
    val served = entriesOf(walking)(walker)
    val entered = Math.ceilDiv(SimulationValidationSpec.lengthOf(served.path(0), served.path(1)), 64).toLong
    steps(simulation = walking, until = entered, inputs = Map(2L -> Vector(demolish(x = 4, y = 2))))
    val replanned = entriesOf(walking)(walker)

    served.path should contain(lane(x = 4, y = 2))
    (replanned.status, replanned.requested, replanned.location) shouldBe (MovementStatus.Moving, Tick(entered), served.path(1))
    replanned.path should contain(lane(x = 16, y = 2))
    replanned.path should not contain lane(x = 4, y = 2)

    val steady = create(
      Wardens(
        Vector(
          Spawn(kind = Kind.Walker, layer = Field, x = 2, y = 6, orders = Vector(0L -> Target.Tile(layer = Lane, x = 10, y = 2)))
        )
      )
    )
    steps(simulation = steady, until = entered, inputs = Map(2L -> Vector(place(name = "wardens.hut", x = 6, y = 6))))
    val kept = entriesOf(steady)(wardensOf(steady)(0))

    (kept.status, kept.requested, kept.location, kept.path) shouldBe (
      MovementStatus.Moving,
      Tick(0L),
      served.path(1),
      served.path
    )
    kept.versions should not be served.versions
    kept.versions shouldBe currentVersions(steady, kept)

    val carting = create(
      Wardens(
        Vector(
          Spawn(kind = Kind.Cart, layer = Lane, x = 6, y = 2, orders = Vector(0L -> Target.Tile(layer = Lane, x = 12, y = 2)))
        )
      )
    )
    val cart = wardensOf(carting)(0)
    steps(
      simulation = carting,
      until = 2L,
      inputs = Map(2L -> Vector(demolish(x = 9, y = 2), place(name = "wardens.gate", x = 9, y = 2)))
    )
    val failed = entriesOf(carting)(cart)

    (failed.status, failed.requested, failed.location, failed.path) shouldBe
      (MovementStatus.Failed, Tick(2L), lane(x = 7, y = 2), Vector.empty)
    lastRunOf(carting, cart) shouldBe 1L
    carting.step()
    lastRunOf(carting, cart) shouldBe 3L
  }

  it should "stop a walker that enters a tile it can no longer stand on and wake it in the same tick" in {
    val simulation = create(
      Wardens(
        Vector(
          Spawn(kind = Kind.Walker, layer = Field, x = 2, y = 8, orders = Vector(0L -> Target.Tile(layer = Field, x = 12, y = 8)))
        )
      )
    )
    val walker = wardensOf(simulation)(0)
    steps(simulation = simulation, until = 3L, inputs = Map(2L -> Vector(place(name = "wardens.hut", x = 3, y = 8))))
    entriesOf(simulation)(walker).status shouldBe MovementStatus.Moving

    simulation.step()
    val lost = entriesOf(simulation)(walker)
    (lost.status, lost.location, lost.goal, lost.path, lost.step, lost.progress) shouldBe
      (
        MovementStatus.RoadLost,
        field(x = 3, y = 8),
        Some(Goal.ToTile(layer = Field.name, tile = TileCoordinate(x = 12, y = 8))),
        Vector.empty,
        0,
        0
      )
    lastRunOf(simulation, walker) shouldBe 4L
  }

  it should "stop a walker whose tile a system makes unenterable before the walker moves on in the same tick" in {
    val simulation = create(
      Wardens(
        spawns = Vector(
          Spawn(kind = Kind.Walker, layer = Field, x = 2, y = 8, orders = Vector(0L -> Target.Tile(layer = Field, x = 12, y = 8)))
        ),
        burial = Some(4L)
      )
    )
    val walker = wardensOf(simulation)(0)
    steps(simulation = simulation, until = 3L, inputs = Map.empty)
    val before = entriesOf(simulation)(walker)
    (before.status, before.location, before.progress) shouldBe (MovementStatus.Moving, field(x = 2, y = 8), 192)

    simulation.step()
    val lost = entriesOf(simulation)(walker)
    (lost.status, lost.location, lost.path, lost.progress) shouldBe (
      MovementStatus.RoadLost,
      field(x = 2, y = 8),
      Vector.empty,
      0
    )
    val ran = lastRunOf(simulation, walker)

    simulation.step()
    (ran, lastRunOf(simulation, walker)) shouldBe (1L, 5L)
  }

  it should "stop every walker standing on a tile it can no longer enter as soon as the map changes" in {
    val module = Wardens(
      spawns = Vector(
        Spawn(kind = Kind.Walker, layer = Field, x = 5, y = 5),
        Spawn(kind = Kind.Walker, layer = Field, x = 2, y = 8, orders = Vector(0L -> Target.Tile(layer = Field, x = 12, y = 8))),
        Spawn(
          kind = Kind.Walker,
          layer = Field,
          x = 7,
          y = 7,
          orders = Vector(0L -> Target.Tile(layer = Field, x = 7, y = 7)),
          priority = 1
        ),
        Spawn(
          kind = Kind.Cart,
          layer = Lane,
          x = 10,
          y = 2,
          orders = Vector(0L -> Target.Tile(layer = Lane, x = 15, y = 2)),
          priority = 2
        ),
        Spawn(kind = Kind.Walker, layer = Field, x = 9, y = 9),
        Spawn(kind = Kind.Walker, layer = Field, x = 5, y = 6, orders = Vector(4L -> Target.Tile(layer = Field, x = 5, y = 9))),
        Spawn(kind = Kind.Walker, layer = Field, x = 5, y = 5, orders = Vector(4L -> Target.Quarry), quarry = Some(0))
      ),
      budget = 1
    )
    val simulation = create(module)
    val wardens = wardensOf(simulation)
    steps(simulation = simulation, until = 1L, inputs = Map.empty)
    entriesOf(simulation).values.map(_.status).toVector shouldBe Vector(
      MovementStatus.Idle,
      MovementStatus.Moving,
      MovementStatus.Arrived,
      MovementStatus.Waiting,
      MovementStatus.Idle,
      MovementStatus.Idle,
      MovementStatus.Idle
    )

    submit(
      simulation,
      place(name = "wardens.hut", x = 5, y = 5),
      place(name = "wardens.hut", x = 2, y = 8),
      place(name = "wardens.hut", x = 7, y = 7),
      demolish(x = 10, y = 2),
      place(name = "wardens.plaza", x = 9, y = 9),
      place(name = "wardens.hut", x = 5, y = 6)
    ).foreach(_ shouldBe Outcome.Accepted)
    simulation.step()
    val lost = entriesOf(simulation)
    var restored = Simulation.restore(module = module, state = simulation.snapshot(), settings = settings(1))

    wardens.values.toVector.map(walker =>
      (lost(walker).status, lost(walker).path, lastRunOf(simulation, walker))
    ) shouldBe Vector(
      (MovementStatus.RoadLost, Vector.empty, 2L),
      (MovementStatus.RoadLost, Vector.empty, 2L),
      (MovementStatus.RoadLost, Vector.empty, 2L),
      (MovementStatus.RoadLost, Vector.empty, 2L),
      (MovementStatus.Idle, Vector.empty, 0L),
      (MovementStatus.RoadLost, Vector.empty, 2L),
      (MovementStatus.RoadLost, Vector.empty, 2L)
    )
    wardens.values.toVector.map(lost(_).goal.isDefined) shouldBe Vector(false, true, true, true, false, false, false)
    lost(wardens(1)).location shouldBe field(x = 2, y = 8)
    simulation.caches().spaces.head.queue shouldBe Vector.empty
    restored.snapshot() shouldBe simulation.snapshot()

    (3 to 20).foreach { _ =>
      simulation.step()
      restored.step()
      restored.snapshot() shouldBe simulation.snapshot()
      restored = Simulation.restore(module = module, state = restored.snapshot(), settings = settings(1))
    }
    entriesOf(simulation)(wardens(5)).status shouldBe MovementStatus.Arrived
    (entriesOf(simulation)(wardens(6)).status, entriesOf(simulation)(wardens(6)).location) shouldBe
      (MovementStatus.Failed, field(x = 5, y = 5))
  }

  it should "stop a walker whose tile the module makes unenterable while setting up the space" in {
    val module = Wardens(
      Vector(
        Spawn(kind = Kind.Walker, layer = Field, x = 5, y = 5, buried = true),
        Spawn(kind = Kind.Walker, layer = Field, x = 6, y = 6)
      )
    )
    val simulation = create(module)

    entriesOf(simulation).values.map(_.status).toVector shouldBe Vector(MovementStatus.RoadLost, MovementStatus.Idle)
    Simulation.restore(module = module, state = simulation.snapshot(), settings = settings(1)).snapshot() shouldBe
      simulation.snapshot()
  }

  it should "lose the goal of a walker whose target is gone and replan a walker whose chosen candidate is gone" in {
    val simulation = create(
      Wardens(
        Vector(
          Spawn(kind = Kind.Walker, layer = Field, x = 2, y = 4, orders = Vector(0L -> Target.Depot(14, 4))),
          Spawn(kind = Kind.Walker, layer = Field, x = 2, y = 10, orders = Vector(0L -> Target.Best(Vector((14, 10), (14, 8)))))
        )
      )
    )
    val wardens = wardensOf(simulation)
    val depots = depotsOf(simulation)
    simulation.step()
    entriesOf(simulation)(wardens(1)).target shouldBe depots(TileCoordinate(x = 14, y = 10))

    steps(simulation = simulation, until = 4L, inputs = Map(3L -> Vector(demolish(x = 14, y = 4), demolish(x = 14, y = 10))))
    val first = entriesOf(simulation)

    (first(wardens(0)).status, first(wardens(0)).location, first(wardens(0)).path) shouldBe
      (MovementStatus.GoalLost, field(x = 3, y = 4), Vector.empty)
    first(wardens(0)).target shouldBe depots(TileCoordinate(x = 14, y = 4))
    lastRunOf(simulation, wardens(0)) shouldBe 4L
    (first(wardens(1)).status, first(wardens(1)).requested, first(wardens(1)).target, first(wardens(1)).path.head) shouldBe
      (MovementStatus.Moving, Tick(4L), depots(TileCoordinate(x = 14, y = 8)), field(x = 3, y = 10))
    lastRunOf(simulation, wardens(1)) shouldBe 1L

    val path = first(wardens(1)).path
    val entered = 4L + Math.ceilDiv(SimulationValidationSpec.lengthOf(path(0), path(1)), 64)
    steps(simulation = simulation, until = entered - 1L, inputs = Map(6L -> Vector(demolish(x = 14, y = 8))))
    entriesOf(simulation)(wardens(1)).status shouldBe MovementStatus.Moving
    simulation.step()
    (
      entriesOf(simulation)(wardens(1)).status,
      entriesOf(simulation)(wardens(1)).location,
      lastRunOf(simulation, wardens(1))
    ) shouldBe
      (MovementStatus.GoalLost, path(1), entered)
  }

  it should "trace replans, lost roads and lost goals when they happen, inputs included" in {
    def wake(entity: EntityId, reason: TraceEvent.Reason): TraceEvent =
      TraceEvent(entity = entity, kind = TraceEvent.Kind.Wake, reason = Some(reason))
    def walking(): Simulation =
      create(
        Wardens(
          Vector(
            Spawn(
              kind = Kind.Walker,
              layer = Field,
              x = 2,
              y = 8,
              orders = Vector(0L -> Target.Tile(layer = Field, x = 12, y = 8))
            )
          )
        )
      )

    val replanning = walking()
    val replanned = TracingSpec.Recorder(SortedSet(wardensOf(replanning)(0)))
    steps(
      simulation = replanning,
      until = 8L,
      inputs =
        Map(3L -> Vector(place(name = "wardens.hut", x = 6, y = 4)), 5L -> Vector(place(name = "wardens.hut", x = 8, y = 8))),
      observer = replanned
    )
    replanned.events should contain(
      8L -> TraceEvent(entity = wardensOf(replanning)(0), kind = TraceEvent.Kind.PathQueued, detail = "replan")
    )

    val stopping = walking()
    val stopped = TracingSpec.Recorder(SortedSet(wardensOf(stopping)(0)))
    steps(
      simulation = stopping,
      until = 4L,
      inputs = Map(2L -> Vector(place(name = "wardens.hut", x = 3, y = 8))),
      observer = stopped
    )
    stopped.events should contain(4L -> wake(entity = wardensOf(stopping)(0), reason = TraceEvent.Reason.RoadLost))

    val standing = create(Wardens(Vector(Spawn(kind = Kind.Walker, layer = Field, x = 5, y = 5))))
    val stood = TracingSpec.Recorder(SortedSet(wardensOf(standing)(0)))
    steps(
      simulation = standing,
      until = 1L,
      inputs = Map(1L -> Vector(place(name = "wardens.hut", x = 5, y = 5))),
      observer = stood
    )
    stood.events shouldBe Vector(1L -> wake(entity = wardensOf(standing)(0), reason = TraceEvent.Reason.RoadLost))

    val losing = create(
      Wardens(Vector(Spawn(kind = Kind.Walker, layer = Field, x = 2, y = 4, orders = Vector(0L -> Target.Depot(14, 4)))))
    )
    val depot = depotsOf(losing)(TileCoordinate(x = 14, y = 4))
    val lost = TracingSpec.Recorder(SortedSet(wardensOf(losing)(0), depot))
    steps(simulation = losing, until = 4L, inputs = Map(3L -> Vector(demolish(x = 14, y = 4))), observer = lost)
    lost.events should contain(3L -> TraceEvent(entity = depot, kind = TraceEvent.Kind.Despawned))
    lost.events should contain(4L -> wake(entity = wardensOf(losing)(0), reason = TraceEvent.Reason.GoalLost))
  }

  it should "follow a moving target, replanning only when the target left the path's last tile at the start of the stage" in {
    def chase(runnerFirst: Boolean): Vector[(Int, MovementStatus, Long, Vector[Int])] = {
      val runner =
        Spawn(kind = Kind.Runner, layer = Field, x = 2, y = 3, orders = Vector(0L -> Target.Tile(layer = Field, x = 6, y = 3)))
      val chaser = Spawn(kind = Kind.Walker, layer = Field, x = 2, y = 9, orders = Vector(0L -> Target.Quarry))
      val simulation = create(
        Wardens(
          if (runnerFirst) Vector(runner, chaser.copy(quarry = Some(0)))
          else Vector(chaser.copy(quarry = Some(1)), runner)
        )
      )
      val chasing = wardensOf(simulation)(if (runnerFirst) 1 else 0)
      (0 until 60).toVector.map { _ =>
        simulation.step()
        val entry = entriesOf(simulation)(chasing)
        (entry.location, entry.status, entry.requested.value, entry.path)
      }
    }
    val chased = chase(runnerFirst = true)

    chase(runnerFirst = false) shouldBe chased
    chased.take(13).map(_._3) shouldBe Vector.fill(12)(0L) :+ 12L
    chased(12)._1 shouldBe field(x = 2, y = 6)
    chased.map(_._3).distinct.size should be > 2
    (chased.last._1, chased.last._2) shouldBe (field(x = 6, y = 3), MovementStatus.Arrived)
  }

  it should "keep every walker on tiles it can enter while the map changes under walkers that come, go and chase each other" in {
    val (state, statistics) = churn(partitions = 2)

    statistics("eager") should be > 0
    statistics("entered") should be > 0
    statistics("goal") should be > 0
    statistics("replan") should be > 0
    churned(partitions = 2) shouldBe state
  }

  it should "validate paths identically for every partition count" in {
    (1 to 4).map(churned).distinct.size shouldBe 1
  }

  private def churning(): Wardens =
    Wardens(
      spawns = (0 until 10).toVector.map(index => Spawn(kind = Kind.Walker, layer = Field, x = 1 + 2 * index, y = 11)) ++
        Vector(
          Spawn(kind = Kind.Cart, layer = Lane, x = 6, y = 2),
          Spawn(kind = Kind.Cart, layer = Lane, x = 12, y = 2),
          Spawn(kind = Kind.Runner, layer = Field, x = 23, y = 11)
        ),
      roaming = true
    )

  private def churnAction(simulation: Simulation, random: Random, tick: Int): Vector[CoreAction] = {
    def tile(): TileCoordinate = TileCoordinate(x = random.nextInt(mapSize.width), y = random.nextInt(mapSize.height - 1))
    val depots = depotsOf(simulation).keys.toVector
    CoreAction.Place(entityType = "wardens.hut", origin = tile(), orientation = None) +: (tick % 3 match {
      case 0 => Vector(CoreAction.Place(entityType = "wardens.hut", origin = tile(), orientation = None))
      case 1 if tick % 2 == 0 && depots.nonEmpty =>
        Vector(CoreAction.Demolish(TileRectangle(origin = depots(random.nextInt(depots.size)), width = 1, height = 1)))
      case 1                         => Vector(CoreAction.Demolish(TileRectangle(origin = tile(), width = 2, height = 2)))
      case _ if random.nextBoolean() =>
        Vector(CoreAction.Place(entityType = "wardens.depot", origin = tile(), orientation = None))
      case _ =>
        Vector(
          random.nextInt(5) match {
            case 0 => CoreAction.PlaceLine(entityType = "wardens.road", from = tile(), to = tile(), routing = Routing.LShape)
            case 1 => CoreAction.Place(entityType = "wardens.gate", origin = tile(), orientation = None)
            case 2 => CoreAction.Place(entityType = "wardens.plaza", origin = tile(), orientation = None)
            case 3 => CoreAction.Place(entityType = "wardens.stair", origin = tile(), orientation = None)
            case _ => CoreAction.Place(entityType = "wardens.depot", origin = tile(), orientation = None)
          }
        )
    })
  }

  private def churned(partitions: Int): SimulationState = {
    val simulation = create(module = churning(), partitions = partitions)
    val random = Random(17L)
    (0 until 60).foreach { tick =>
      submit(simulation, churnAction(simulation = simulation, random = random, tick = tick)*): Unit
      simulation.step()
    }
    simulation.snapshot()
  }

  private def churn(partitions: Int): (SimulationState, Map[String, Int]) = {
    val continuous = create(module = churning(), partitions = partitions)
    var simulation = create(module = churning(), partitions = partitions)
    val random = Random(17L)
    var statistics = Map("eager" -> 0, "entered" -> 0, "goal" -> 0, "replan" -> 0)
    def count(key: String, found: Int): Unit = statistics = statistics.updated(key, statistics(key) + found)

    (0 until 60).foreach { tick =>
      val before = entriesOf(simulation)
      val actions = churnAction(simulation = simulation, random = random, tick = tick)
      submit(simulation, actions*) shouldBe submit(continuous, actions*)
      simulation.step()
      continuous.step()
      val after = entriesOf(simulation)
      val waiting = after.values.toVector.filter(_.status == MovementStatus.Waiting)

      withClue(s"tick [$tick]: ") {
        simulation.snapshot() shouldBe continuous.snapshot()
        simulation.caches().spaces.head.queue shouldBe
          waiting.sortBy(entry => (entry.priority, entry.requested.value, entry.entity)).map(_.entity)
        after.values.foreach { entry =>
          (canStand(simulation, entry) || entry.status == MovementStatus.RoadLost) shouldBe true
        }
      }

      after.values.foreach { entry =>
        before.get(entry.entity).foreach { previous =>
          val lost = entry.status == MovementStatus.RoadLost && previous.status != MovementStatus.RoadLost
          if (lost && entry.location == previous.location) count("eager", 1)
          if (lost && entry.location != previous.location) count("entered", 1)
          if (entry.status == MovementStatus.GoalLost && previous.status == MovementStatus.Moving) count("goal", 1)
          if (
            previous.status == MovementStatus.Moving && entry.requested.value == tick.toLong &&
            lastRunOf(simulation, entry.entity) != tick.toLong
          ) count("replan", 1)
        }
      }
      if (tick % 7 == 6) {
        val restored = Simulation.restore(module = churning(), state = simulation.snapshot(), settings = settings(partitions))
        restored.caches() shouldBe simulation.caches()
        simulation = restored
      }
    }

    (simulation.snapshot(), statistics)
  }

  private def canStand(simulation: Simulation, entry: SimulationState.MovementEntry): Boolean = {
    val position = entry.location % tiles
    val tile = TileCoordinate(x = position % mapSize.width, y = position / mapSize.width)
    val layer = entry.location / tiles
    val profile = simulation.inspect(SpaceId(0))(_.typeOf(entry.entity)) match {
      case warden: Warden => warden.profile
      case other          => fail(s"Entity [${entry.entity.value}] has the unexpected type [${other.name}]")
    }
    val occupant = simulation.inspect(SpaceId(0))(_.occupant(tile))
    val name = if (occupant.isEmpty) "" else simulation.inspect(SpaceId(0))(_.typeOf(occupant).name)
    val classOf = (layer, name) match {
      case (0, "wardens.hut")                         => "rock"
      case (0, "wardens.plaza")                       => "paved"
      case (0, _)                                     => "grass"
      case (_, "wardens.road") | (_, "wardens.stair") => "lane"
      case (_, "wardens.gate")                        => "gate"
      case _                                          => ""
    }
    profile.layers.exists(found =>
      found.layer == Vector(Field.name, Lane.name)(layer) && found.weights.exists(_.movementClass == classOf)
    )
  }

  private def steps(
    simulation: Simulation,
    until: Long,
    inputs: Map[Long, Vector[CoreAction]],
    observer: TickObserver = TickObserver.Silent
  ): Unit =
    while (simulation.tick.value <= until) {
      inputs
        .get(simulation.tick.value)
        .foreach(actions =>
          observed(simulation = simulation, actions = actions, observer = observer).foreach(_ shouldBe Outcome.Accepted)
        )
      simulation.step(observer)
    }

  private def place(name: String, x: Int, y: Int): CoreAction =
    CoreAction.Place(entityType = name, origin = TileCoordinate(x = x, y = y), orientation = None)

  private def demolish(x: Int, y: Int): CoreAction =
    CoreAction.Demolish(TileRectangle(origin = TileCoordinate(x = x, y = y), width = 1, height = 1))

  private def submit(simulation: Simulation, actions: CoreAction*): Vector[Outcome] =
    observed(simulation = simulation, actions = actions.toVector, observer = TickObserver.Silent)

  private def observed(simulation: Simulation, actions: Vector[CoreAction], observer: TickObserver): Vector[Outcome] =
    simulation
      .submit(
        inputs = actions.zipWithIndex.map { (action, sequence) =>
          InputAction(
            tick = simulation.tick,
            player = PlayerId(1),
            sequence = simulation.tick.value * 16L + sequence,
            space = SpaceId(0),
            payload = Payload.Core(action)
          )
        },
        observer = observer
      )
      .map(_.outcome)
      .toVector

  private def settings(partitions: Int): SimulationSettings =
    SimulationSettings(partitions = partitions, wheelSize = 8, initialCapacity = 4)

  private def create(module: Wardens, partitions: Int = 1): Simulation =
    Simulation.create(
      module = module,
      seed = 5L,
      spaces = Seq(SpaceId(0)),
      settings = settings(partitions),
      maps = SortedMap(SpaceId(0) -> content)
    )

  private def entriesOf(simulation: Simulation): SortedMap[EntityId, SimulationState.MovementEntry] =
    SortedMap.from(
      simulation.snapshot().spaces.head.movement.getOrElse(fail("No movement state")).entries.map(entry => entry.entity -> entry)
    )

  private def currentVersions(simulation: Simulation, entry: SimulationState.MovementEntry): Vector[(Int, Long)] = {
    val layers = simulation.snapshot().spaces.head.movement.getOrElse(fail("No movement state")).layers
    entry.versions.map((key, _) => key -> layers(key / mapSize.chunkCount).versions(key % mapSize.chunkCount))
  }

  private def wardensOf(simulation: Simulation): SortedMap[Int, EntityId] =
    simulation.inspect(SpaceId(0)) { view =>
      val found = Vector.newBuilder[(Int, EntityId)]
      simulation.module.entityTypes.collect { case warden: Warden => warden }.foreach { warden =>
        view.foreach(warden)(id => found += (view.get(warden.number, id) -> id))
      }
      SortedMap.from(found.result())
    }

  private def depotsOf(simulation: Simulation): SortedMap[TileCoordinate, EntityId] =
    simulation.inspect(SpaceId(0)) { view =>
      val found = Vector.newBuilder[(TileCoordinate, EntityId)]
      simulation.module.entityTypes.filter(_.name == "wardens.depot").foreach { depot =>
        view.foreach(depot)(id => found += (view.placementOf(id).origin -> id))
      }
      SortedMap.from(found.result())(using Ordering.by[TileCoordinate, Int](_.value))
    }

  private def lastRunOf(simulation: Simulation, walker: EntityId): Long =
    simulation.inspect(SpaceId(0)) { view =>
      view.typeOf(walker) match {
        case warden: Warden => view.get(warden.lastRun, walker)
        case other          => fail(s"Entity [${walker.value}] has the unexpected type [${other.name}]")
      }
    }
}

object SimulationValidationSpec {
  val mapSize: MapSize = MapSize(width = 24, height = 12)

  val tiles: Int = mapSize.width * mapSize.height

  object Ground extends TileLayers {
    val terrain: TileLayer.OfInt = intLayer("wardens.terrain")
  }

  val Field: MovementLayer = MovementLayer(
    name = "wardens.field",
    kind = MovementLayer.Kind.Grid,
    classes = Vector("grass", "rock", "paved"),
    terrain = Some(Ground.terrain)
  )
  val Lane: MovementLayer =
    MovementLayer(name = "wardens.lane", kind = MovementLayer.Kind.Network, classes = Vector("lane", "gate"))
  val Stairs: Transition = Transition(name = "wardens.stairs", from = Field.name, to = Lane.name, cost = 256)
  val Walking: CostProfile = CostProfile(
    name = "wardens.walking",
    layers = Vector(
      CostProfile.Layer(layer = Field.name, weights = Vector(CostProfile.Weight("grass", 1), CostProfile.Weight("paved", 1))),
      CostProfile.Layer(layer = Lane.name, weights = Vector(CostProfile.Weight("lane", 1)))
    ),
    transitions = Vector(Stairs.name)
  )
  val Carting: CostProfile = CostProfile(
    name = "wardens.carting",
    layers = Vector(CostProfile.Layer(layer = Lane.name, weights = Vector(CostProfile.Weight("lane", 1))))
  )
  val Wander: RandomPurpose = RandomPurpose("wardens.wander")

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
        layers = Vector(ColumnState.IntValues("wardens.terrain", MapContent.rowMajor(mapSize).map(_ => 1))),
        structures = (1 to 20).toVector.map { x =>
          structure(entityType = if (x == 4 || x == 16) "wardens.stair" else "wardens.road", x = x, y = 2)
        } ++ Vector(
          structure(entityType = "wardens.depot", x = 14, y = 4),
          structure(entityType = "wardens.depot", x = 14, y = 8),
          structure(entityType = "wardens.depot", x = 14, y = 10)
        )
      )
  }

  enum Kind {
    case Walker, Cart, Runner
  }

  sealed trait Target

  object Target {
    final case class Tile(layer: MovementLayer, x: Int, y: Int) extends Target
    final case class Depot(x: Int, y: Int) extends Target
    final case class Best(depots: Vector[(Int, Int)]) extends Target
    case object Quarry extends Target
  }

  final case class Spawn(
    kind: Kind,
    layer: MovementLayer,
    x: Int,
    y: Int,
    orders: Vector[(Long, Target)] = Vector.empty,
    priority: Int = 0,
    quarry: Option[Int] = None,
    buried: Boolean = false
  )

  def field(x: Int, y: Int): Int = y * mapSize.width + x

  def lane(x: Int, y: Int): Int = tiles + y * mapSize.width + x

  def lengthOf(from: Int, to: Int): Int = {
    val columns = Math.abs((from % tiles) % mapSize.width - (to % tiles) % mapSize.width)
    val rows = Math.abs((from % tiles) / mapSize.width - (to % tiles) / mapSize.width)
    if (from / tiles != to / tiles) Stairs.cost else if (columns + rows == 2) 362 else 256
  }

  abstract class Warden(typeName: String, val home: MovementLayer, val profile: CostProfile, speed: Int)
      extends EntityType(
        name = typeName,
        phase = Phase.Walkers,
        movement = Some(Movement(profile = profile.name, speed = speed))
      ) {
    val number: Column.OfInt = intColumn("number")
    val lastRun: Column.OfLong = longColumn("last-run")
    val quarry: Column.OfEntityId = entityColumn("quarry", ColumnWriter.Systems)

    protected def act(context: EntityContext.Update): WakeRequest

    final override def update(context: EntityContext.Update): WakeRequest = {
      context.set(lastRun, context.tick.value)
      act(context)
    }
  }

  abstract class Structure(
    typeName: String,
    typePhase: Phase,
    surfaces: Vector[Placement.Surface],
    passages: Vector[Placement.Passage]
  ) extends EntityType(
        name = typeName,
        phase = typePhase,
        placement = Some(
          Placement(
            variants = Vector(Placement.Variant(footprint = Footprint.rectangle(width = 1, height = 1), passages = passages)),
            surfaces = surfaces
          )
        )
      ) {
    override def update(context: EntityContext.Update): WakeRequest = WakeRequest.Never
  }

  final class Wardens(spawns: Vector[Spawn], budget: Int = 1 << 20, roaming: Boolean = false, burial: Option[Long] = None)
      extends GameModule {
    object Road
        extends Structure(
          typeName = "wardens.road",
          typePhase = Phase.Terrain,
          surfaces = Vector(Placement.Surface(Lane.name, "lane"), Placement.Surface(Field.name, "grass")),
          passages = Vector.empty
        )

    object Gate
        extends Structure(
          typeName = "wardens.gate",
          typePhase = Phase.Terrain,
          surfaces = Vector(Placement.Surface(Lane.name, "gate"), Placement.Surface(Field.name, "grass")),
          passages = Vector.empty
        )

    object Stair
        extends Structure(
          typeName = "wardens.stair",
          typePhase = Phase.Terrain,
          surfaces = Vector(Placement.Surface(Lane.name, "lane"), Placement.Surface(Field.name, "grass")),
          passages = Vector(Placement.Passage(Stairs.name, TileOffset(0, 0)))
        )

    object Hut
        extends Structure(
          typeName = "wardens.hut",
          typePhase = Phase.Buildings,
          surfaces = Vector(Placement.Surface(Field.name, "rock")),
          passages = Vector.empty
        )

    object Plaza
        extends Structure(
          typeName = "wardens.plaza",
          typePhase = Phase.Terrain,
          surfaces = Vector(Placement.Surface(Field.name, "paved")),
          passages = Vector.empty
        )

    object Depot
        extends Structure(
          typeName = "wardens.depot",
          typePhase = Phase.Buildings,
          surfaces = Vector(Placement.Surface(Field.name, "grass")),
          passages = Vector.empty
        )

    object Walker extends Warden(typeName = "wardens.walker", home = Field, profile = Walking, speed = 64) {
      override protected def act(context: EntityContext.Update): WakeRequest = behave(this, context)
    }

    object Cart extends Warden(typeName = "wardens.cart", home = Lane, profile = Carting, speed = 128) {
      override protected def act(context: EntityContext.Update): WakeRequest = behave(this, context)
    }

    object Runner extends Warden(typeName = "wardens.runner", home = Field, profile = Walking, speed = 32) {
      override protected def act(context: EntityContext.Update): WakeRequest = behave(this, context)
    }

    object Dispatch
        extends SimulationSystem[(Int, Int)](name = "wardens.dispatch", stage = SystemStage.End, cadence = 4L, offset = 1L) {
      override def compute(context: SystemView.Compute): (Int, Int) = {
        val random = context.random(Wander)
        (random.nextInt(mapSize.width), random.nextInt(1 << 16))
      }

      override def commit(context: SystemView.Commit, result: (Int, Int)): Unit =
        if (roaming) {
          val wardens = Vector.newBuilder[EntityId]
          context.foreach(Walker)(wardens += _)
          context.foreach(Runner)(wardens += _)
          val found = wardens.result()
          context.spawn(Walker, WakeRequest.at(Tick(context.tick.value + 1L))) { spawned =>
            spawned.locate(layer = Field.name, tile = TileCoordinate(x = result._1, y = mapSize.height - 1))
            spawned.set(Walker.number, -1)
            spawned.set(Walker.quarry, if (found.isEmpty) EntityId.Empty else found(result._2 % found.size))
          }: Unit
        }
    }

    object Burial
        extends SimulationSystem[Vector[TileCoordinate]](
          name = "wardens.burial",
          stage = SystemStage.Start,
          cadence = 1024L,
          offset = burial.getOrElse(0L)
        ) {
      override def compute(context: SystemView.Compute): Vector[TileCoordinate] = {
        val found = Vector.newBuilder[TileCoordinate]
        context.foreach(Walker)(walker => found += context.locationOf(walker).tile)
        found.result()
      }

      override def commit(context: SystemView.Commit, result: Vector[TileCoordinate]): Unit =
        result.foreach(tile => context.set(layer = Ground.terrain, tile = tile, value = 2))
    }

    override val id: ModuleId = ModuleId("wardens")
    override val apiVersion: Int = EngineApi.Version
    override val schemaVersion: Int = 1
    override val behaviorVersion: Int = 1
    override val entityTypes: Seq[EntityType] = Seq(Road, Gate, Stair, Hut, Plaza, Depot, Walker, Cart, Runner)
    override val tileLayers: Seq[TileLayer] = Ground.layers
    override val areaEffects: Seq[AreaEffect] = Seq.empty
    override val movementLayers: Seq[MovementLayer] = Seq(Field, Lane)
    override val costProfiles: Seq[CostProfile] = Seq(Walking, Carting)
    override val transitions: Seq[Transition] = Seq(Stairs)
    override val pathingSettings: PathingSettings = PathingSettings(budget = budget)
    override val placementConditions: Seq[PlacementCondition] = Seq.empty
    override val placementHandler: PlacementHandler = PlacementHandler.Free
    override val undoSettings: UndoSettings = UndoSettings.Disabled
    override val systems: Seq[SimulationSystem[?]] = Seq(Dispatch) ++ burial.map(_ => Burial)
    override val eventHandlers: Seq[EventHandler] = Seq.empty
    override val actionHandlers: Seq[ActionHandler] = Seq.empty
    override val randomPurposes: Seq[RandomPurpose] = Seq(Wander)
    override val migrations: Seq[ModuleMigration] = Seq.empty

    override def initialize(context: SystemView.Setup): Unit = {
      val spawned = spawns.zipWithIndex.map { (spawn, number) =>
        val warden = wardenOf(spawn.kind)
        context.spawn(warden, WakeRequest.at(Tick(0L))) { found =>
          found.locate(layer = spawn.layer.name, tile = TileCoordinate(x = spawn.x, y = spawn.y))
          found.set(warden.number, number)
        }
      }
      spawns.zip(spawned).foreach { (spawn, id) =>
        spawn.quarry.foreach(quarry => context.set(column = wardenOf(spawn.kind).quarry, entity = id, value = spawned(quarry)))
        if (spawn.buried) context.set(layer = Ground.terrain, tile = TileCoordinate(x = spawn.x, y = spawn.y), value = 2)
      }
    }

    private def wardenOf(kind: Kind): Warden =
      kind match {
        case Kind.Walker => Walker
        case Kind.Cart   => Cart
        case Kind.Runner => Runner
      }

    private def behave(warden: Warden, context: EntityContext.Update): WakeRequest =
      if (roaming) roam(warden, context) else follow(warden, context)

    private def follow(warden: Warden, context: EntityContext.Update): WakeRequest = {
      val number = context.get(warden.number)
      val tick = context.tick.value
      val spawn = spawns(number)
      spawn.orders.filter(_._1 == tick).foreach { (_, target) =>
        val goal = target match {
          case Target.Tile(layer, x, y) => Goal.ToTile(layer = layer.name, tile = TileCoordinate(x = x, y = y))
          case Target.Depot(x, y)       => Goal.ToEntity(depotAt(context = context, x = x, y = y))
          case Target.Best(depots)      =>
            Goal.BestOf(candidates = depots.map((x, y) => depotAt(context = context, x = x, y = y)), maxCost = Long.MaxValue)
          case Target.Quarry => Goal.ToEntity(context.get(warden.quarry))
        }
        context.route(goal = goal, priority = spawn.priority, shared = false)
      }
      spawn.orders.map(_._1).filter(_ > tick).minOption match {
        case Some(next) => WakeRequest.at(Tick(next))
        case None       => WakeRequest.Never
      }
    }

    private def roam(warden: Warden, context: EntityContext.Update): WakeRequest = {
      val status = context.statusOf(context.self)
      if (status == MovementStatus.Idle || status == MovementStatus.Arrived || status == MovementStatus.Failed) {
        val random = context.random(Wander)
        val depots = Vector.newBuilder[EntityId]
        context.foreach(Depot, mapSize.bounds)(depots += _)
        val found = depots.result()
        val quarry = context.get(warden.quarry)
        val goal = random.nextInt(4) match {
          case 0 if found.nonEmpty => Goal.ToEntity(found(random.nextInt(found.size)))
          case 1 if found.nonEmpty => Goal.BestOf(candidates = found, maxCost = Long.MaxValue)
          case 2 if !quarry.isEmpty && quarry != context.self && context.isAlive(quarry) => Goal.ToEntity(quarry)
          case _                                                                         =>
            Goal.ToTile(
              layer = warden.home.name,
              tile = TileCoordinate(x = random.nextInt(mapSize.width), y = random.nextInt(mapSize.height - 1))
            )
        }
        context.route(goal = goal, priority = random.nextInt(3), shared = false)
      }
      WakeRequest.Never
    }

    private def depotAt(context: EntityContext, x: Int, y: Int): EntityId = {
      val found = Vector.newBuilder[EntityId]
      context.foreach(Depot, TileRectangle(origin = TileCoordinate(x = x, y = y), width = 1, height = 1))(found += _)
      found.result().head
    }
  }
}
