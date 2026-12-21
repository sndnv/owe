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
import io.github.sndnv.owe.api.map.Footprint
import io.github.sndnv.owe.api.map.MapSize
import io.github.sndnv.owe.api.map.Orientation
import io.github.sndnv.owe.api.map.TileCoordinate
import io.github.sndnv.owe.api.map.TileLayer
import io.github.sndnv.owe.api.map.TileLayers
import io.github.sndnv.owe.api.map.TileOffset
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
import io.github.sndnv.owe.api.movement.Position
import io.github.sndnv.owe.api.movement.Segment
import io.github.sndnv.owe.api.movement.Transition
import io.github.sndnv.owe.api.placement.Placement
import io.github.sndnv.owe.api.placement.PlacementCondition
import io.github.sndnv.owe.api.placement.PlacementHandler
import io.github.sndnv.owe.api.placement.UndoSettings
import io.github.sndnv.owe.api.random.RandomPurpose
import io.github.sndnv.owe.api.system.SimulationSystem
import io.github.sndnv.owe.api.system.SystemView
import io.github.sndnv.owe.simulation.map.MapContent
import io.github.sndnv.owe.simulation.tick.TickObserver
import io.github.sndnv.owe.simulation.tick.TickStage
import io.github.sndnv.owe.simulation.tick.TraceEvent
import io.github.sndnv.owe.simulation.tick.TracingSpec
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import scala.collection.immutable.SortedMap
import scala.collection.immutable.SortedSet
import scala.collection.mutable

class SimulationMotionSpec extends AnyFlatSpec with Matchers {
  import SimulationMotionSpec.Kind
  import SimulationMotionSpec.Lane
  import SimulationMotionSpec.Meadow
  import SimulationMotionSpec.Reads
  import SimulationMotionSpec.Runner
  import SimulationMotionSpec.Runners
  import SimulationMotionSpec.Spawn
  import SimulationMotionSpec.Stages
  import SimulationMotionSpec.Travellers
  import SimulationMotionSpec.centreOf
  import SimulationMotionSpec.content
  import SimulationMotionSpec.expected
  import SimulationMotionSpec.keysOf
  import SimulationMotionSpec.lane
  import SimulationMotionSpec.lengthsOf
  import SimulationMotionSpec.locationOf
  import SimulationMotionSpec.mapSize
  import SimulationMotionSpec.meadow
  import SimulationMotionSpec.toLane
  import SimulationMotionSpec.toMeadow

  "A Simulation" should "move walkers along their paths at their speeds, as a closed form of the ticks since their paths were served" in {
    val continuous = create(Runners(Travellers))
    var restored = create(Runners(Travellers))
    val stages = Stages()
    continuous.step(stages)
    restored.step()
    val walkers = walkersOf(continuous)
    val served = entriesOf(continuous)
    val kinds = SortedMap.from(walkers.map((number, walker) => walker -> Travellers(number).kind))
    def arrivalOf(walker: EntityId): Option[Long] = expected(served = served(walker), kind = kinds(walker), tick = 0L).arrival
    def moving(tick: Long): Int =
      walkers.values.count(walker =>
        expected(served = served(walker), kind = kinds(walker), tick = tick).entry.status == MovementStatus.Moving
      )

    served.values.map(_.status).toVector shouldBe Vector.fill(6)(MovementStatus.Moving) :+ MovementStatus.Idle
    (1L to 60L).foreach { tick =>
      restored = Simulation.restore(module = Runners(Travellers), state = restored.snapshot(), settings = settings(1))
      readsOf(restored) shouldBe readsOf(continuous)
      continuous.step(stages)
      restored.step()
      val entries = entriesOf(continuous)
      val reads = readsOf(continuous)

      withClue(s"tick [$tick]: ") {
        restored.snapshot() shouldBe continuous.snapshot()
        walkers.values.foreach { walker =>
          val found = expected(served = served(walker), kind = kinds(walker), tick = tick)
          entries(walker) shouldBe found.entry
          reads(walker) shouldBe Reads(
            location = locationOf(found.entry.location),
            status = found.entry.status,
            position = found.position,
            segment = found.segment
          )
          lastRunOf(continuous, walker) shouldBe
            arrivalOf(walker).filter(_ <= tick).getOrElse(if (served(walker).status == MovementStatus.Moving) 1L else 0L)
        }
        stages.moved.last shouldBe moving(tick - 1L)
        stages.updated.last shouldBe walkers.values.count(walker =>
          (tick == 1L && served(walker).status == MovementStatus.Moving) || arrivalOf(walker).contains(tick)
        )
      }
    }

    walkers.filter((_, walker) => arrivalOf(walker).exists(_ <= 60L)).keys.toVector shouldBe Vector(0, 2, 3, 4, 5)
    arrivalOf(walkers(4)).exists(_ < served(walkers(4)).path.size - 1L) shouldBe true
    served(walkers(3)).path should contain(lane(x = 4, y = 2))
    served(walkers(5)).path should contain(lane(x = 14, y = 2))
  }

  it should "move walkers identically for every partition count" in {
    def run(partitions: Int): (SimulationState, Vector[Int], Vector[Int]) = {
      val simulation = create(module = Runners(Travellers), partitions = partitions)
      val stages = Stages()
      (0 until 50).foreach(_ => simulation.step(stages))
      (simulation.snapshot(), stages.moved.toVector, stages.updated.toVector)
    }

    (1 to 4).map(run).distinct.size shouldBe 1
  }

  it should "wake an arriving walker in the walker update of its arrival tick, once, even when a timer wakes it then too" in {
    val simulation = create(
      Runners(
        Vector(
          Spawn(kind = Kind.Pacer, layer = Meadow, x = 2, y = 9, orders = Vector(0L -> Some(toMeadow(x = 2, y = 5)), 4L -> None)),
          Spawn(kind = Kind.Plodder, layer = Meadow, x = 8, y = 8)
        )
      )
    )
    val stages = Stages()
    (0 to 4).foreach(_ => simulation.step(stages))
    val pacer = walkersOf(simulation)(0)

    stages.moved.toVector shouldBe Vector(0, 1, 1, 1, 1)
    stages.updated.toVector shouldBe Vector(2, 1, 0, 0, 1)
    entriesOf(simulation)(pacer).status shouldBe MovementStatus.Arrived
    entriesOf(simulation)(pacer).location shouldBe meadow(x = 2, y = 5)
    lastRunOf(simulation, pacer) shouldBe 4L
  }

  it should "trace an arrival as a wake in the tick it arrives and a timer in the tick the walker asks for it" in {
    val simulation = create(
      Runners(
        Vector(
          Spawn(kind = Kind.Pacer, layer = Meadow, x = 2, y = 9, orders = Vector(0L -> Some(toMeadow(x = 2, y = 5)), 4L -> None))
        )
      )
    )
    val pacer = walkersOf(simulation)(0)
    val recorder = TracingSpec.Recorder(SortedSet(pacer))
    (0 to 4).foreach(_ => simulation.step(recorder))

    recorder.events should contain(
      0L -> TraceEvent(entity = pacer, kind = TraceEvent.Kind.Wake, reason = Some(TraceEvent.Reason.Timer), detail = "4")
    )
    recorder.events should contain(
      4L -> TraceEvent(entity = pacer, kind = TraceEvent.Kind.Wake, reason = Some(TraceEvent.Reason.Arrived))
    )
  }

  it should "start a new route from the last tile a walker entered, dropping its progress" in {
    val simulation = create(
      Runners(
        Vector(
          Spawn(
            kind = Kind.Strider,
            layer = Meadow,
            x = 2,
            y = 9,
            orders = Vector(0L -> Some(toLane(x = 10, y = 2)), 5L -> Some(toMeadow(x = 10, y = 9)))
          )
        )
      )
    )
    simulation.step()
    val walker = walkersOf(simulation)(0)
    val first = entriesOf(simulation)(walker)
    (1 to 5).foreach(_ => simulation.step())
    val dropped = expected(served = first, kind = Kind.Strider, tick = 5L).entry
    val rerouted = entriesOf(simulation)(walker)

    dropped.progress should be > 0
    (rerouted.location, rerouted.status, rerouted.requested, rerouted.step, rerouted.progress) shouldBe
      (dropped.location, MovementStatus.Moving, Tick(5L), 0, 0)
    (rerouted.path.head, rerouted.path.last) shouldBe (dropped.location, meadow(x = 10, y = 9))
    simulation.inspect(SpaceId(0))(_.positionOf(walker)) shouldBe centreOf(dropped.location)
  }

  it should "cross a free transition at the start of a path in the next tick's motion" in {
    val module = Runners(
      Vector(Spawn(kind = Kind.Hopper, layer = Lane, x = 14, y = 2, orders = Vector(0L -> Some(toMeadow(x = 14, y = 4)))))
    )
    val simulation = create(module)
    simulation.step()
    val walker = walkersOf(simulation)(0)
    def reads: Reads = readsOf(simulation)(walker)

    entriesOf(simulation)(walker).path shouldBe Vector(
      lane(x = 14, y = 2),
      meadow(x = 14, y = 2),
      meadow(x = 14, y = 3),
      meadow(x = 14, y = 4)
    )
    reads shouldBe Reads(
      location = Location(layer = Lane.name, tile = TileCoordinate(x = 14, y = 2)),
      status = MovementStatus.Moving,
      position = Position(layer = Lane.name, x = 3712, y = 640),
      segment = Some(
        Segment(
          from = Location(layer = Lane.name, tile = TileCoordinate(x = 14, y = 2)),
          to = Location(layer = Meadow.name, tile = TileCoordinate(x = 14, y = 2)),
          start = Tick(0L),
          end = Tick(1L)
        )
      )
    )
    Simulation.restore(module = module, state = simulation.snapshot(), settings = settings(1)).snapshot() shouldBe simulation
      .snapshot()

    simulation.step()
    (entriesOf(simulation)(walker).step, entriesOf(simulation)(walker).progress) shouldBe (2, 44)
    reads shouldBe Reads(
      location = Location(layer = Meadow.name, tile = TileCoordinate(x = 14, y = 3)),
      status = MovementStatus.Moving,
      position = Position(layer = Meadow.name, x = 3712, y = 940),
      segment = Some(
        Segment(
          from = Location(layer = Meadow.name, tile = TileCoordinate(x = 14, y = 3)),
          to = Location(layer = Meadow.name, tile = TileCoordinate(x = 14, y = 4)),
          start = Tick(1L),
          end = Tick(2L)
        )
      )
    )

    simulation.step()
    reads shouldBe Reads(
      location = Location(layer = Meadow.name, tile = TileCoordinate(x = 14, y = 4)),
      status = MovementStatus.Arrived,
      position = Position(layer = Meadow.name, x = 3712, y = 1152),
      segment = None
    )
    lastRunOf(simulation, walker) shouldBe 2L
  }

  it should "start a segment no earlier than tick 0 when a restored walker is slower than its progress suggests" in {
    val spawns =
      Vector(Spawn(kind = Kind.Strider, layer = Meadow, x = 2, y = 9, orders = Vector(0L -> Some(toLane(x = 10, y = 2)))))
    val simulation = create(Runners(spawns))
    (0 to 3).foreach(_ => simulation.step())
    val walker = walkersOf(simulation)(0)
    val entry = entriesOf(simulation)(walker)
    val length = lengthsOf(path = entry.path, crossing = 700)(entry.step)
    val slowed =
      Simulation.restore(module = Runners(spawns = spawns, slow = true), state = simulation.snapshot(), settings = settings(1))

    entry.progress should be > 3
    simulation.inspect(SpaceId(0))(_.segmentOf(walker)).map(_.start) shouldBe Some(Tick(3L - entry.progress / 97))
    slowed.inspect(SpaceId(0))(_.segmentOf(walker)).map(segment => (segment.start, segment.end)) shouldBe
      Some((Tick(0L), Tick(3L + length - entry.progress)))
  }

  it should "restore walkers only from entries whose steps, step and progress fit their paths and cost profiles" in {
    val module = Runners(Travellers)
    val simulation = create(module)
    (0 to 3).foreach(_ => simulation.step())
    val state = simulation.snapshot()
    val walkers = walkersOf(simulation)
    val strider = entriesOf(simulation)(walkers(0))
    val length = lengthsOf(path = strider.path, crossing = 700)(strider.step)
    def edited(number: Int)(edit: SimulationState.MovementEntry => SimulationState.MovementEntry): SimulationState =
      state.copy(spaces = state.spaces.map { space =>
        space.copy(movement = space.movement.map { found =>
          found.copy(entries = found.entries.map(entry => if (entry.entity == walkers(number)) edit(entry) else entry))
        })
      })
    def moving(path: Vector[Int])(entry: SimulationState.MovementEntry): SimulationState.MovementEntry =
      entry.copy(
        location = path.head,
        status = MovementStatus.Moving,
        path = path,
        versions = keysOf(path).map { key =>
          key -> state.spaces.head.movement.fold(-1L)(_.layers(key / mapSize.chunkCount).versions(key % mapSize.chunkCount))
        },
        step = 0,
        progress = 0
      )
    def stale(path: Vector[Int])(entry: SimulationState.MovementEntry): SimulationState.MovementEntry = {
      val current = moving(path)(entry)
      current.copy(versions = current.versions.init :+ current.versions.last.copy(_2 = current.versions.last._2 - 1L))
    }
    def restore(restored: SimulationState): SimulationState =
      Simulation.restore(module = module, state = restored, settings = settings(1)).snapshot()
    val accepted = Vector(
      edited(0)(_.copy(progress = length - 1)),
      edited(0)(moving(Vector(meadow(x = 3, y = 3), meadow(x = 4, y = 4)))),
      edited(0)(moving(Vector(meadow(x = 4, y = 2), lane(x = 4, y = 2), lane(x = 5, y = 2)))),
      edited(0)(moving(Vector(lane(x = 5, y = 2), lane(x = 4, y = 2), meadow(x = 4, y = 2)))),
      edited(3)(moving(Vector(meadow(x = 4, y = 2), lane(x = 4, y = 2), lane(x = 5, y = 2)))),
      edited(0)(stale(Vector(lane(x = 15, y = 2), lane(x = 16, y = 2), lane(x = 16, y = 3))))
    )

    strider.status shouldBe MovementStatus.Moving
    accepted.foreach(edit => restore(edit) shouldBe edit)
    an[IllegalArgumentException] should be thrownBy restore(edited(0)(_.copy(progress = length)))
    an[IllegalArgumentException] should be thrownBy restore(edited(0)(_.copy(progress = -1)))
    an[IllegalArgumentException] should be thrownBy restore(edited(0)(_.copy(step = -1)))
    an[IllegalArgumentException] should be thrownBy restore(edited(0)(found => found.copy(step = found.step + 1)))
    an[IllegalArgumentException] should be thrownBy restore(
      edited(0)(found => found.copy(location = found.path.last, step = found.path.size - 1))
    )
    an[IllegalArgumentException] should be thrownBy restore(edited(0)(moving(Vector(meadow(x = 3, y = 3), meadow(x = 5, y = 3)))))
    an[IllegalArgumentException] should be thrownBy restore(edited(0)(moving(Vector(meadow(x = 3, y = 3), meadow(x = 4, y = 5)))))
    an[IllegalArgumentException] should be thrownBy restore(
      edited(0)(moving(Vector(meadow(x = 3, y = 3), meadow(x = 4, y = 3), meadow(x = 6, y = 3))))
    )
    an[IllegalArgumentException] should be thrownBy restore(edited(0)(moving(Vector(meadow(x = 3, y = 3), meadow(x = 3, y = 3)))))
    an[IllegalArgumentException] should be thrownBy restore(edited(0)(moving(Vector(lane(x = 3, y = 2), lane(x = 4, y = 3)))))
    an[IllegalArgumentException] should be thrownBy restore(edited(0)(moving(Vector(meadow(x = 4, y = 2), lane(x = 5, y = 2)))))
    an[IllegalArgumentException] should be thrownBy restore(edited(1)(moving(Vector(meadow(x = 3, y = 2), lane(x = 3, y = 2)))))
    an[IllegalArgumentException] should be thrownBy restore(
      edited(3)(entry => moving(Vector(meadow(x = 4, y = 2), lane(x = 4, y = 2), lane(x = 5, y = 2)))(entry).copy(progress = 1))
    )
    the[IllegalArgumentException] thrownBy restore(
      edited(0)(moving(Vector(meadow(x = 3, y = 2), lane(x = 3, y = 2), lane(x = 4, y = 2))))
    ) should have message
      s"requirement failed: Movement entry of entity [${walkers(0).value}] has a path its profile cannot walk although its versions are current"
    an[IllegalArgumentException] should be thrownBy restore(edited(0)(moving(Vector(lane(x = 3, y = 2), lane(x = 3, y = 3)))))
    an[IllegalArgumentException] should be thrownBy restore(edited(6)(_.copy(progress = 1)))
    an[IllegalArgumentException] should be thrownBy restore(edited(6)(_.copy(step = 1)))
  }

  private def settings(partitions: Int): SimulationSettings =
    SimulationSettings(partitions = partitions, wheelSize = 8, initialCapacity = 4)

  private def create(module: Runners, partitions: Int = 1): Simulation =
    Simulation.create(
      module = module,
      seed = 3L,
      spaces = Seq(SpaceId(0)),
      settings = settings(partitions),
      maps = SortedMap(SpaceId(0) -> content)
    )

  private def entriesOf(simulation: Simulation): SortedMap[EntityId, SimulationState.MovementEntry] =
    SortedMap.from(
      simulation.snapshot().spaces.head.movement.getOrElse(fail("No movement state")).entries.map(entry => entry.entity -> entry)
    )

  private def walkersOf(simulation: Simulation): SortedMap[Int, EntityId] =
    simulation.inspect(SpaceId(0)) { view =>
      val found = Vector.newBuilder[(Int, EntityId)]
      simulation.module.entityTypes.collect { case runner: Runner => runner }.foreach { runner =>
        view.foreach(runner)(id => found += (view.get(runner.number, id) -> id))
      }
      SortedMap.from(found.result())
    }

  private def readsOf(simulation: Simulation): SortedMap[EntityId, Reads] = {
    val walkers = entriesOf(simulation).keys.toVector
    simulation.inspect(SpaceId(0)) { view =>
      SortedMap.from(walkers.map { walker =>
        walker -> Reads(
          location = view.locationOf(walker),
          status = view.statusOf(walker),
          position = view.positionOf(walker),
          segment = view.segmentOf(walker)
        )
      })
    }
  }

  private def lastRunOf(simulation: Simulation, walker: EntityId): Long =
    simulation.inspect(SpaceId(0)) { view =>
      view.typeOf(walker) match {
        case runner: Runner => view.get(runner.lastRun, walker)
        case other          => fail(s"Entity [${walker.value}] has the unexpected type [${other.name}]")
      }
    }
}

object SimulationMotionSpec {
  val mapSize: MapSize = MapSize(width = 24, height = 12)

  val tiles: Int = mapSize.width * mapSize.height

  object Ground extends TileLayers {
    val terrain: TileLayer.OfInt = intLayer("runners.terrain")
  }

  val Meadow: MovementLayer = MovementLayer(
    name = "runners.meadow",
    kind = MovementLayer.Kind.Grid,
    classes = Vector("grass"),
    terrain = Some(Ground.terrain)
  )
  val Lane: MovementLayer = MovementLayer(name = "runners.lane", kind = MovementLayer.Kind.Network, classes = Vector("lane"))
  val Ramp: Transition = Transition(name = "runners.ramp", from = Meadow.name, to = Lane.name, cost = 700)
  val Hop: Transition = Transition(name = "runners.hop", from = Lane.name, to = Meadow.name, cost = 0)
  val Grounded: CostProfile = CostProfile(
    name = "runners.grounded",
    layers = Vector(CostProfile.Layer(layer = Meadow.name, weights = Vector(CostProfile.Weight("grass", 1))))
  )
  val Walking: CostProfile = Grounded.copy(
    name = "runners.walking",
    layers = Grounded.layers :+ CostProfile.Layer(layer = Lane.name, weights = Vector(CostProfile.Weight("lane", 1))),
    transitions = Vector(Ramp.name)
  )
  val Hopping: CostProfile = Walking.copy(name = "runners.hopping", transitions = Vector(Ramp.name, Hop.name))

  val content: MapContent =
    MapContent
      .flat(mapSize)
      .copy(
        layers = Vector(ColumnState.IntValues("runners.terrain", MapContent.rowMajor(mapSize).map(_ => 1))),
        structures = (2 to 20).toVector.map { x =>
          MapContent.Structure(
            entityType = x match {
              case 4  => "runners.ramp"
              case 14 => "runners.hop"
              case _  => "runners.road"
            },
            origin = TileCoordinate(x = x, y = 2),
            orientation = Orientation.Rotated0,
            variant = 0,
            faction = FactionId.Empty
          )
        }
      )

  enum Kind(val speed: Int, val crossing: Int) {
    case Strider extends Kind(speed = 97, crossing = Ramp.cost)
    case Plodder extends Kind(speed = 1, crossing = -1)
    case Pacer extends Kind(speed = 256, crossing = Ramp.cost)
    case Hopper extends Kind(speed = 300, crossing = Hop.cost)
    case Dasher extends Kind(speed = 1000, crossing = Hop.cost)
  }

  final case class Spawn(kind: Kind, layer: MovementLayer, x: Int, y: Int, orders: Vector[(Long, Option[Goal])] = Vector.empty)

  final case class Reads(location: Location, status: MovementStatus, position: Position, segment: Option[Segment])

  final case class Expected(
    entry: SimulationState.MovementEntry,
    position: Position,
    segment: Option[Segment],
    arrival: Option[Long]
  )

  val Travellers: Vector[Spawn] = Vector(
    Spawn(kind = Kind.Strider, layer = Meadow, x = 2, y = 9, orders = Vector(0L -> Some(toLane(x = 10, y = 2)))),
    Spawn(kind = Kind.Plodder, layer = Meadow, x = 5, y = 6, orders = Vector(0L -> Some(toMeadow(x = 6, y = 7)))),
    Spawn(kind = Kind.Pacer, layer = Meadow, x = 20, y = 10, orders = Vector(0L -> Some(toMeadow(x = 3, y = 4)))),
    Spawn(kind = Kind.Hopper, layer = Meadow, x = 2, y = 9, orders = Vector(0L -> Some(toLane(x = 10, y = 2)))),
    Spawn(kind = Kind.Dasher, layer = Meadow, x = 22, y = 11, orders = Vector(0L -> Some(toLane(x = 2, y = 2)))),
    Spawn(kind = Kind.Hopper, layer = Lane, x = 18, y = 2, orders = Vector(0L -> Some(toMeadow(x = 16, y = 6)))),
    Spawn(kind = Kind.Plodder, layer = Meadow, x = 8, y = 8)
  )

  final class Stages extends TickObserver {
    val moved: mutable.ArrayBuffer[Int] = mutable.ArrayBuffer.empty
    val updated: mutable.ArrayBuffer[Int] = mutable.ArrayBuffer.empty

    override def started(space: SpaceId, stage: TickStage): Unit = ()

    override def finished(space: SpaceId, stage: TickStage, count: Int): Unit =
      stage match {
        case TickStage.Motion        => moved += count
        case TickStage.WalkersUpdate => updated += count
        case _                       => ()
      }
  }

  abstract class Runner(typeName: String, profile: CostProfile, speed: Int)
      extends EntityType(
        name = typeName,
        phase = Phase.Walkers,
        movement = Some(Movement(profile = profile.name, speed = speed))
      ) {
    val number: Column.OfInt = intColumn("number")
    val lastRun: Column.OfLong = longColumn("last-run")

    protected def act(context: EntityContext.Update): WakeRequest

    final override def update(context: EntityContext.Update): WakeRequest = {
      context.set(lastRun, context.tick.value)
      act(context)
    }
  }

  abstract class Deck(typeName: String, passages: Vector[Placement.Passage])
      extends EntityType(
        name = typeName,
        phase = Phase.Terrain,
        placement = Some(
          Placement(
            variants = Vector(Placement.Variant(footprint = Footprint.rectangle(width = 1, height = 1), passages = passages)),
            surfaces = Vector(Placement.Surface(Lane.name, "lane"), Placement.Surface(Meadow.name, "grass"))
          )
        )
      ) {
    override def update(context: EntityContext.Update): WakeRequest = WakeRequest.Never
  }

  final class Runners(spawns: Vector[Spawn], slow: Boolean = false) extends GameModule {
    object Road extends Deck(typeName = "runners.road", passages = Vector.empty)

    object RampDeck extends Deck(typeName = "runners.ramp", passages = Vector(Placement.Passage(Ramp.name, TileOffset(0, 0))))

    object HopDeck extends Deck(typeName = "runners.hop", passages = Vector(Placement.Passage(Hop.name, TileOffset(0, 0))))

    object Strider extends Runner(typeName = "runners.strider", profile = Walking, speed = paced(Kind.Strider)) {
      override protected def act(context: EntityContext.Update): WakeRequest = behave(this, context)
    }

    object Plodder extends Runner(typeName = "runners.plodder", profile = Grounded, speed = paced(Kind.Plodder)) {
      override protected def act(context: EntityContext.Update): WakeRequest = behave(this, context)
    }

    object Pacer extends Runner(typeName = "runners.pacer", profile = Walking, speed = paced(Kind.Pacer)) {
      override protected def act(context: EntityContext.Update): WakeRequest = behave(this, context)
    }

    object Hopper extends Runner(typeName = "runners.hopper", profile = Hopping, speed = paced(Kind.Hopper)) {
      override protected def act(context: EntityContext.Update): WakeRequest = behave(this, context)
    }

    object Dasher extends Runner(typeName = "runners.dasher", profile = Hopping, speed = paced(Kind.Dasher)) {
      override protected def act(context: EntityContext.Update): WakeRequest = behave(this, context)
    }

    override val id: ModuleId = ModuleId("runners")
    override val apiVersion: Int = EngineApi.Version
    override val schemaVersion: Int = 1
    override val behaviorVersion: Int = 1
    override val entityTypes: Seq[EntityType] = Seq(Road, RampDeck, HopDeck, Strider, Plodder, Pacer, Hopper, Dasher)
    override val tileLayers: Seq[TileLayer] = Ground.layers
    override val areaEffects: Seq[AreaEffect] = Seq.empty
    override val movementLayers: Seq[MovementLayer] = Seq(Meadow, Lane)
    override val costProfiles: Seq[CostProfile] = Seq(Grounded, Walking, Hopping)
    override val transitions: Seq[Transition] = Seq(Ramp, Hop)
    override val pathingSettings: PathingSettings = PathingSettings(budget = 1 << 20)
    override val placementConditions: Seq[PlacementCondition] = Seq.empty
    override val placementHandler: PlacementHandler = PlacementHandler.Free
    override val undoSettings: UndoSettings = UndoSettings.Disabled
    override val systems: Seq[SimulationSystem[?]] = Seq.empty
    override val eventHandlers: Seq[EventHandler] = Seq.empty
    override val actionHandlers: Seq[ActionHandler] = Seq.empty
    override val randomPurposes: Seq[RandomPurpose] = Seq.empty
    override val migrations: Seq[ModuleMigration] = Seq.empty

    override def initialize(context: SystemView.Setup): Unit =
      spawns.zipWithIndex.foreach { (spawn, number) =>
        val runner = runnerOf(spawn.kind)
        context.spawn(runner, WakeRequest.at(Tick(0L))) { spawned =>
          spawned.locate(layer = spawn.layer.name, tile = TileCoordinate(x = spawn.x, y = spawn.y))
          spawned.set(runner.number, number)
        }: Unit
      }

    private def paced(kind: Kind): Int =
      if (slow) 1 else kind.speed

    private def runnerOf(kind: Kind): Runner =
      kind match {
        case Kind.Strider => Strider
        case Kind.Plodder => Plodder
        case Kind.Pacer   => Pacer
        case Kind.Hopper  => Hopper
        case Kind.Dasher  => Dasher
      }

    private def behave(runner: Runner, context: EntityContext.Update): WakeRequest = {
      val tick = context.tick.value
      val orders = spawns(context.get(runner.number)).orders
      orders
        .filter(_._1 == tick)
        .foreach((_, goal) => goal.foreach(found => context.route(goal = found, priority = 0, shared = false)))
      orders.map(_._1).filter(_ > tick).minOption match {
        case Some(next) => WakeRequest.at(Tick(next))
        case None       => WakeRequest.Never
      }
    }
  }

  def toLane(x: Int, y: Int): Goal = Goal.ToTile(layer = Lane.name, tile = TileCoordinate(x = x, y = y))

  def toMeadow(x: Int, y: Int): Goal = Goal.ToTile(layer = Meadow.name, tile = TileCoordinate(x = x, y = y))

  def meadow(x: Int, y: Int): Int = y * mapSize.width + x

  def lane(x: Int, y: Int): Int = tiles + y * mapSize.width + x

  def locationOf(step: Int): Location =
    Location(
      layer = Vector(Meadow.name, Lane.name)(step / tiles),
      tile = TileCoordinate(x = (step % tiles) % mapSize.width, y = (step % tiles) / mapSize.width)
    )

  def centreOf(step: Int): Position = {
    val location = locationOf(step)
    Position(layer = location.layer, x = location.tile.x * 256 + 128, y = location.tile.y * 256 + 128)
  }

  def lengthsOf(path: Vector[Int], crossing: Int): Vector[Int] =
    path.lazyZip(path.tail).map { (from, to) =>
      val start = locationOf(from)
      val end = locationOf(to)
      if (start.layer != end.layer) crossing
      else if (start.tile.x != end.tile.x && start.tile.y != end.tile.y) 362
      else 256
    }

  def keysOf(path: Vector[Int]): Vector[Int] =
    path.map(step => (step / tiles) * mapSize.chunkCount + mapSize.chunkIndex(locationOf(step).tile)).distinct.sorted

  def expected(served: SimulationState.MovementEntry, kind: Kind, tick: Long): Expected =
    if (served.status != MovementStatus.Moving)
      Expected(entry = served, position = centreOf(served.location), segment = None, arrival = None)
    else {
      val speed = kind.speed.toLong
      val start = served.requested.value
      val ends = lengthsOf(path = served.path, crossing = kind.crossing).scanLeft(0L)(_ + _)
      val distance = (tick - start) * speed
      val arrival = Some(start + Math.ceilDiv(ends.last, speed))
      if (distance >= ends.last)
        Expected(
          entry = served
            .copy(location = served.path.last, status = MovementStatus.Arrived, path = Vector.empty, versions = Vector.empty),
          position = centreOf(served.path.last),
          segment = None,
          arrival = arrival
        )
      else {
        val step = ends.lastIndexWhere(_ <= distance)
        val progress = distance - ends(step)
        val from = locationOf(served.path(step))
        val to = locationOf(served.path(step + 1))
        val fraction = (progress * 256 / (ends(step + 1) - ends(step))).toInt
        val centre = centreOf(served.path(step))
        Expected(
          entry = served.copy(location = served.path(step), step = step, progress = progress.toInt),
          position = centre.copy(
            x = centre.x + Integer.signum(to.tile.x - from.tile.x) * fraction,
            y = centre.y + Integer.signum(to.tile.y - from.tile.y) * fraction
          ),
          segment = Some(
            Segment(
              from = from,
              to = to,
              start = Tick(start + Math.ceilDiv(ends(step), speed)),
              end = Tick(start + Math.ceilDiv(ends(step + 1), speed))
            )
          ),
          arrival = arrival
        )
      }
    }
}
