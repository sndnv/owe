package io.github.sndnv.owe.simulation

import io.github.sndnv.owe.api.core.FactionId
import io.github.sndnv.owe.api.core.SpaceId
import io.github.sndnv.owe.api.core.Tick
import io.github.sndnv.owe.api.decay.Decay
import io.github.sndnv.owe.api.decay.DecayingCounter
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
import io.github.sndnv.owe.api.map.Footprint
import io.github.sndnv.owe.api.map.MapSize
import io.github.sndnv.owe.api.map.Orientation
import io.github.sndnv.owe.api.map.TileCoordinate
import io.github.sndnv.owe.api.map.TileLayer
import io.github.sndnv.owe.api.map.TileLayers
import io.github.sndnv.owe.api.module.EngineApi
import io.github.sndnv.owe.api.module.GameModule
import io.github.sndnv.owe.api.module.ModuleId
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
import io.github.sndnv.owe.simulation.tick.TraceEvent
import io.github.sndnv.owe.simulation.tick.TracingSpec
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import scala.collection.immutable.SortedMap
import scala.collection.immutable.SortedSet

class SimulationStampSpec extends AnyFlatSpec with Matchers {
  import SimulationStampSpec.Caller
  import SimulationStampSpec.Criers
  import SimulationStampSpec.Kind
  import SimulationStampSpec.Notices
  import SimulationStampSpec.Spawn
  import SimulationStampSpec.mapSize

  "A Simulation" should "update step-waking walkers in every tick they enter a tile and stamp around every tile they entered" in {
    val simulation = create(
      Criers(
        roads = Vector(2, 5, 8).flatMap(y => (2 to 14).map(_ -> y)),
        spawns = Vector(
          Spawn(kind = Kind.Runner, x = 2, y = 2, goals = Vector(14 -> 2)),
          Spawn(kind = Kind.Crier, x = 2, y = 5, goals = Vector(14 -> 5)),
          Spawn(kind = Kind.Plodder, x = 2, y = 8, goals = Vector(14 -> 8))
        )
      )
    )

    (0 to 26).foreach(_ => simulation.step())

    heardAlong(simulation = simulation, y = 2) shouldBe 0L +: (3 to 14).toVector.map(x => Math.ceilDiv(2 * (x - 2), 5).toLong)
    heardAlong(simulation = simulation, y = 5) shouldBe 1L +: (3 to 14).toVector.map(x => 2L * (x - 2))
    heardAlong(simulation = simulation, y = 8) shouldBe (1L +: Vector.fill(11)(0L)) :+ 24L
    heardTiles(simulation) shouldBe 27
    walkersOf(simulation).map((caller, id) => valueOf(simulation)(_.get(caller.updates, id))) shouldBe Vector(6, 14, 3)
  }

  it should "trace the wakes of a step-waking walker at every tile it enters, the last one as its arrival" in {
    val simulation = create(
      Criers(
        roads = (2 to 14).toVector.map(_ -> 5),
        spawns = Vector(Spawn(kind = Kind.Crier, x = 2, y = 5, goals = Vector(14 -> 5)))
      )
    )
    val crier = walkersOf(simulation).head._2
    val recorder = TracingSpec.Recorder(SortedSet(crier))
    (0 to 26).foreach(_ => simulation.step(recorder))
    val reasons = recorder.events.flatMap(_._2.reason)

    reasons.count(_ == TraceEvent.Reason.Step) shouldBe 11
    reasons.count(_ == TraceEvent.Reason.Arrived) shouldBe 1
  }

  it should "apply stamps after the walker phase, where later stages see them, without changing movement versions" in {
    val simulation = create(
      Criers(
        roads = (2 to 14).toVector.map(_ -> 5),
        spawns = Vector(Spawn(kind = Kind.Crier, x = 2, y = 5, goals = Vector(14 -> 5), range = 1))
      )
    )
    simulation.step()
    val movement = simulation.snapshot().spaces.head.movement.map(_.layers)
    val chunks = simulation.snapshot().spaces.head.map.map(_.versions.sum)
    val (crier, id) = walkersOf(simulation).head

    val observed = (1 to 6).toVector.map { _ =>
      simulation.step()
      (valueOf(simulation)(_.get(crier.seen, id)), valueOf(simulation)(_.get(crier.echo, id)))
    }

    observed shouldBe Vector((0L, 1L), (1L, 2L), (1L, 2L), (2L, 4L), (2L, 4L), (4L, 6L))
    valueOf(simulation)(_.statusOf(id)) shouldBe MovementStatus.Moving
    simulation.snapshot().spaces.head.movement.map(_.layers) shouldBe movement
    simulation.snapshot().spaces.head.map.map(_.versions.sum).exists(sum => chunks.exists(_ < sum)) shouldBe true
  }

  it should "keep a house served until the level-th decay boundary after its last stamp, for every spawn order and partition count" in {
    def timeline(spawns: Vector[Spawn], schedule: Vector[Long], partitions: Int): Vector[Boolean] = {
      val module = Criers(roads = (2 to 14).toVector.map(_ -> 5), houses = Vector(6 -> 3), spawns = spawns, schedule = schedule)
      val simulation = create(module = module, partitions = partitions)
      val house = valueOf(simulation) { view =>
        val found = Vector.newBuilder[EntityId]
        view.foreach(module.House)(found += _)
        found.result().head
      }
      (0 to 40).toVector.map { _ =>
        simulation.step()
        valueOf(simulation)(_.get(module.House.served, house))
      }
    }
    val near = Spawn(kind = Kind.Herald, x = 5, y = 5, range = 2)
    val far = Spawn(kind = Kind.Herald, x = 4, y = 5, range = 3)
    def served(periods: (Int, Int)*): Vector[Boolean] =
      (0 to 40).toVector.map(tick => periods.exists((from, until) => tick >= from && tick <= until))

    timeline(spawns = Vector(near), schedule = Vector(6L), partitions = 1) shouldBe served(7 -> 23)
    timeline(spawns = Vector(near), schedule = Vector(6L, 20L), partitions = 1) shouldBe served(7 -> 33)
    timeline(spawns = Vector(near), schedule = Vector(6L, 24L), partitions = 1) shouldBe served(7 -> 23, 25 -> 40)
    for {
      spawns <- Vector(Vector(near, far), Vector(far, near))
      partitions <- 1 to 4
    } timeline(spawns = spawns, schedule = Vector(6L, 20L), partitions = partitions) shouldBe served(7 -> 33)
  }

  it should "stamp identically after restores and for every partition count" in {
    val continuous = create(module = bustling(), partitions = 2)
    var restored = create(module = bustling(), partitions = 2)

    (0 until 60).foreach { tick =>
      if (tick % 7 == 0) restored = Simulation.restore(module = bustling(), state = restored.snapshot(), settings = settings(3))
      continuous.step()
      restored.step()

      withClue(s"tick [$tick]: ") {
        restored.snapshot() shouldBe continuous.snapshot()
      }
    }

    heardTiles(continuous) should be > 100
    walkersOf(continuous).map((caller, id) => valueOf(continuous)(_.get(caller.updates, id))).forall(_ > 1) shouldBe true
    (1 to 4)
      .map { partitions =>
        val simulation = create(module = bustling(), partitions = partitions)
        (0 until 60).foreach(_ => simulation.step())
        simulation.snapshot()
      }
      .distinct
      .size shouldBe 1
  }

  it should "reject stamps from entities that are not located walkers and stamps with negative ranges" in {
    val houses = create(Criers(roads = (2 to 14).toVector.map(_ -> 5), houses = Vector(6 -> 3), misuse = true))
    val walkers = create(
      Criers(roads = (2 to 14).toVector.map(_ -> 5), spawns = Vector(Spawn(kind = Kind.Crier, x = 2, y = 5, range = -1)))
    )

    an[IllegalArgumentException] should be thrownBy houses.step()
    an[IllegalArgumentException] should be thrownBy walkers.step()
  }

  private def bustling(): Criers =
    Criers(
      roads = (Vector(2, 6, 10).flatMap(y => (1 to 18).map(_ -> y)) ++
        Vector(2, 10, 17).flatMap(x => (3 to 9).filter(_ != 6).map(x -> _))).distinct.sorted,
      houses = Vector(4 -> 3, 12 -> 7, 6 -> 8),
      spawns = Vector(
        Spawn(kind = Kind.Runner, x = 1, y = 2, range = 1, loudness = 5),
        Spawn(kind = Kind.Runner, x = 18, y = 10, loudness = 9),
        Spawn(kind = Kind.Crier, x = 10, y = 6, range = 2, loudness = 3),
        Spawn(kind = Kind.Crier, x = 2, y = 9, range = 1, loudness = 7),
        Spawn(kind = Kind.Plodder, x = 17, y = 3, range = 1, loudness = 4),
        Spawn(kind = Kind.Herald, x = 9, y = 6, range = 2, loudness = 6),
        Spawn(kind = Kind.Herald, x = 5, y = 2, range = 3, loudness = 2)
      ),
      speed = 192,
      schedule = (1L until 60L by 4L).toVector,
      wander = true
    )

  private def heardAlong(simulation: Simulation, y: Int): Vector[Long] =
    valueOf(simulation)(view => (2 to 14).toVector.map(x => view.get(Notices.heard, TileCoordinate(x = x, y = y)).value))

  private def heardTiles(simulation: Simulation): Int =
    valueOf(simulation)(view => MapContent.rowMajor(mapSize).count(tile => view.get(Notices.heard, tile).value > 0L))

  private def walkersOf(simulation: Simulation): Vector[(Caller, EntityId)] =
    valueOf(simulation) { view =>
      val found = Vector.newBuilder[(Caller, EntityId)]
      simulation.module.entityTypes.foreach {
        case caller: Caller => view.foreach(caller)(id => found += caller -> id)
        case _              => ()
      }
      found.result().sortBy(_._2)
    }

  private def valueOf[A](simulation: Simulation)(read: SystemView => A): A =
    simulation.inspect(SpaceId(0))(read)

  private def settings(partitions: Int): SimulationSettings =
    SimulationSettings(partitions = partitions, wheelSize = 8, initialCapacity = 4)

  private def create(module: Criers, partitions: Int = 1): Simulation =
    Simulation.create(
      module = module,
      seed = 11L,
      spaces = Seq(SpaceId(0)),
      settings = settings(partitions),
      maps = SortedMap(SpaceId(0) -> module.content)
    )
}

object SimulationStampSpec {
  val mapSize: MapSize = MapSize(width = 20, height = 12)

  val Street: MovementLayer = MovementLayer(name = "criers.street", kind = MovementLayer.Kind.Network, classes = Vector("road"))
  val Calling: CostProfile = CostProfile(
    name = "criers.calling",
    layers = Vector(CostProfile.Layer(layer = Street.name, weights = Vector(CostProfile.Weight("road", 1))))
  )
  val Wander: RandomPurpose = RandomPurpose("criers.wander")
  val Level: Int = 2
  val Lapse: Decay = Decay.Periodic(cadence = 10L, offset = 3L)

  val Restarts: Vector[MovementStatus] = Vector(
    MovementStatus.Idle,
    MovementStatus.Arrived,
    MovementStatus.Failed,
    MovementStatus.GoalLost,
    MovementStatus.RoadLost
  )

  object Notices extends TileLayers {
    val heard: TileLayer.OfTick = tickLayer("criers.heard")
    val loudness: TileLayer.OfInt = intLayer("criers.loudness")
    val tally: TileLayer.OfLong = longLayer("criers.tally")
  }

  enum Kind {
    case Crier, Runner, Plodder, Herald
  }

  final case class Spawn(kind: Kind, x: Int, y: Int, goals: Vector[(Int, Int)] = Vector.empty, range: Int = 0, loudness: Int = 1)

  abstract class Caller(typeName: String, speed: Int, stepWakes: Boolean)
      extends EntityType(
        name = typeName,
        phase = Phase.Walkers,
        movement = Some(Movement(profile = Calling.name, speed = speed, stepWakes = stepWakes))
      ) {
    val spawn: Column.OfInt = intColumn("spawn")
    val range: Column.OfInt = intColumn("range")
    val loudness: Column.OfInt = intColumn("loudness")
    val leg: Column.OfInt = intColumn("leg")
    val updates: Column.OfInt = intColumn("updates")
    val seen: Column.OfLong = longColumn("seen")
    val echo: Column.OfLong = longColumn("echo", ColumnWriter.Systems)

    protected def proceed(context: EntityContext.Update): WakeRequest

    final override def update(context: EntityContext.Update): WakeRequest = {
      context.set(updates, context.get(updates) + 1)
      val reach = context.get(range)
      val loud = context.get(loudness)
      context.stamp(layer = Notices.heard, range = reach, value = context.tick)
      context.stamp(layer = Notices.loudness, range = reach, value = loud)
      context.stamp(layer = Notices.tally, range = reach, value = context.tick.value * 16L + loud)
      context.set(seen, context.get(Notices.heard, context.locationOf(context.self).tile).value)
      proceed(context)
    }
  }

  final class Criers(
    roads: Vector[(Int, Int)],
    houses: Vector[(Int, Int)] = Vector.empty,
    spawns: Vector[Spawn] = Vector.empty,
    speed: Int = 128,
    schedule: Vector[Long] = Vector.empty,
    wander: Boolean = false,
    misuse: Boolean = false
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
        .copy(structures =
          structures(entityType = "criers.road", tiles = roads) ++ structures(entityType = "criers.house", tiles = houses)
        )
    }

    object RoadTile
        extends EntityType(
          name = "criers.road",
          phase = Phase.Terrain,
          placement = Some(
            Placement(
              variants = Vector(Placement.Variant(footprint = Footprint.rectangle(width = 1, height = 1))),
              surfaces = Vector(Placement.Surface(Street.name, "road"))
            )
          )
        ) {
      override def update(context: EntityContext.Update): WakeRequest = WakeRequest.Never
    }

    object House
        extends EntityType(
          name = "criers.house",
          phase = Phase.Buildings,
          placement =
            Some(Placement(variants = Vector(Placement.Variant(footprint = Footprint.rectangle(width = 2, height = 2)))))
        ) {
      val served: Column.OfBoolean = booleanColumn("served")

      override def update(context: EntityContext.Update): WakeRequest = {
        val area = context.placementOf(context.self).area
        val heard = (for {
          y <- area.origin.y until area.origin.y + area.height
          x <- area.origin.x until area.origin.x + area.width
        } yield context.get(Notices.heard, TileCoordinate(x = x, y = y)).value).max
        context.set(
          served,
          heard > 0L && DecayingCounter.value(level = Level, since = Tick(heard), now = context.tick, decay = Lapse) > 0
        )
        if (misuse) context.stamp(layer = Notices.loudness, range = 0, value = 1)
        WakeRequest.at(Tick(context.tick.value + 1L))
      }
    }

    object Crier extends Caller(typeName = "criers.crier", speed = speed, stepWakes = true) {
      override protected def proceed(context: EntityContext.Update): WakeRequest = walk(caller = this, context = context)
    }

    object Runner extends Caller(typeName = "criers.runner", speed = 640, stepWakes = true) {
      override protected def proceed(context: EntityContext.Update): WakeRequest = walk(caller = this, context = context)
    }

    object Plodder extends Caller(typeName = "criers.plodder", speed = 128, stepWakes = false) {
      override protected def proceed(context: EntityContext.Update): WakeRequest = walk(caller = this, context = context)
    }

    object Herald extends Caller(typeName = "criers.herald", speed = 128, stepWakes = false) {
      override protected def proceed(context: EntityContext.Update): WakeRequest =
        wakeAfter(context.tick.value)
    }

    object Listener
        extends SimulationSystem[Vector[(Caller, EntityId, Long)]](
          name = "criers.listener",
          stage = SystemStage.AfterWalkers,
          cadence = 1L,
          offset = 0L
        ) {
      override def compute(context: SystemView.Compute): Vector[(Caller, EntityId, Long)] = {
        val found = Vector.newBuilder[(Caller, EntityId, Long)]
        callers.foreach { caller =>
          context.foreach(caller)(id => found += ((caller, id, context.get(Notices.heard, context.locationOf(id).tile).value)))
        }
        found.result()
      }

      override def commit(context: SystemView.Commit, result: Vector[(Caller, EntityId, Long)]): Unit =
        result.foreach((caller, id, heard) => context.set(column = caller.echo, entity = id, value = heard))
    }

    private val callers: Vector[Caller] = Vector(Crier, Runner, Plodder, Herald)

    private def walk(caller: Caller, context: EntityContext.Update): WakeRequest = {
      if (Restarts.contains(context.statusOf(context.self))) {
        val goals = spawns(context.get(caller.spawn)).goals
        val leg = context.get(caller.leg)
        if (wander) {
          val (x, y) = roads(context.random(Wander).nextInt(roads.size))
          context.route(
            goal = Goal.ToTile(layer = Street.name, tile = TileCoordinate(x = x, y = y)),
            priority = 0,
            shared = false
          )
        } else if (leg < goals.size) {
          val (x, y) = goals(leg)
          context.route(
            goal = Goal.ToTile(layer = Street.name, tile = TileCoordinate(x = x, y = y)),
            priority = 0,
            shared = false
          )
          context.set(caller.leg, leg + 1)
        }
      }
      WakeRequest.Never
    }

    private def wakeAfter(tick: Long): WakeRequest =
      schedule.find(_ > tick).fold(WakeRequest.Never)(at => WakeRequest.at(Tick(at)))

    override val id: ModuleId = ModuleId("criers")
    override val apiVersion: Int = EngineApi.Version
    override val schemaVersion: Int = 1
    override val behaviorVersion: Int = 1
    override val entityTypes: Seq[EntityType] = Seq(RoadTile, House, Crier, Runner, Plodder, Herald)
    override val tileLayers: Seq[TileLayer] = Notices.layers
    override val areaEffects: Seq[AreaEffect] = Seq.empty
    override val movementLayers: Seq[MovementLayer] = Seq(Street)
    override val costProfiles: Seq[CostProfile] = Seq(Calling)
    override val transitions: Seq[Transition] = Seq.empty
    override val pathingSettings: PathingSettings = PathingSettings(budget = 1 << 20)
    override val placementConditions: Seq[PlacementCondition] = Seq.empty
    override val placementHandler: PlacementHandler = PlacementHandler.Free
    override val undoSettings: UndoSettings = UndoSettings.Disabled
    override val systems: Seq[SimulationSystem[?]] = Seq(Listener)
    override val eventHandlers: Seq[EventHandler] = Seq.empty
    override val actionHandlers: Seq[ActionHandler] = Seq.empty
    override val randomPurposes: Seq[RandomPurpose] = Seq(Wander)
    override val migrations: Seq[ModuleMigration] = Seq.empty

    override def initialize(context: SystemView.Setup): Unit =
      spawns.zipWithIndex.foreach { (spawn, index) =>
        val caller = spawn.kind match {
          case Kind.Crier   => Crier
          case Kind.Runner  => Runner
          case Kind.Plodder => Plodder
          case Kind.Herald  => Herald
        }
        val wake = if (spawn.kind == Kind.Herald) wakeAfter(-1L) else WakeRequest.at(Tick(0L))
        context.spawn(caller, wake) { spawned =>
          spawned.locate(layer = Street.name, tile = TileCoordinate(x = spawn.x, y = spawn.y))
          spawned.set(caller.spawn, index)
          spawned.set(caller.range, spawn.range)
          spawned.set(caller.loudness, spawn.loudness)
        }: Unit
      }
  }
}
