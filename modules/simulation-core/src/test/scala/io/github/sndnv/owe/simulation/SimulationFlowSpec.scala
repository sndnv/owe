package io.github.sndnv.owe.simulation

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
import io.github.sndnv.owe.api.map.Footprint
import io.github.sndnv.owe.api.map.MapSize
import io.github.sndnv.owe.api.map.TileCoordinate
import io.github.sndnv.owe.api.map.TileLayer
import io.github.sndnv.owe.api.map.TileLayers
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
import io.github.sndnv.owe.simulation.map.LayerRegistry
import io.github.sndnv.owe.simulation.map.MapContent
import io.github.sndnv.owe.simulation.movement.GridOracle
import io.github.sndnv.owe.simulation.movement.MovementRegistry
import io.github.sndnv.owe.simulation.store.EntityTypeRegistry
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import scala.collection.immutable.SortedMap
import scala.collection.mutable
import scala.util.Random

class SimulationFlowSpec extends AnyFlatSpec with Matchers {
  import SimulationFlowSpec.Grass
  import SimulationFlowSpec.Ground
  import SimulationFlowSpec.Misuse
  import SimulationFlowSpec.Pilgrims
  import SimulationFlowSpec.Rock
  import SimulationFlowSpec.contentOf
  import SimulationFlowSpec.mapSize
  import SimulationFlowSpec.maze
  import SimulationFlowSpec.open
  import SimulationFlowSpec.terrainOf
  import SimulationFlowSpec.tile

  "A Simulation" should "serve shared routes at one expansion each and walk them one field direction at a time" in {
    val starts = Vector((1, 4), (6, 9), (10, 8))
    def run(shared: Boolean): (Vector[Vector[MovementStatus]], Vector[Long]) = {
      val simulation =
        create(module = Pilgrims(starts = starts, shrine = tile(6, 4), shared = shared, budget = 2), content = open)
      val walks = mutable.TreeMap.empty[EntityId, Vector[TileCoordinate]]
      val statuses = (0 until 12).toVector.map { _ =>
        simulation.step()
        record(simulation = simulation, walks = walks)
        entriesOf(simulation).values.toVector.map(_.status)
      }
      (statuses.take(3) :+ statuses.last, walks.values.toVector.map(walk => lengthOf(walk)))
    }
    val (sharedStatuses, sharedCosts) = run(shared = true)
    val (privateStatuses, privateCosts) = run(shared = false)

    sharedStatuses shouldBe Vector(
      Vector(MovementStatus.Moving, MovementStatus.Moving, MovementStatus.Waiting),
      Vector.fill(3)(MovementStatus.Moving),
      Vector.fill(3)(MovementStatus.Moving),
      Vector.fill(3)(MovementStatus.Arrived)
    )
    privateStatuses shouldBe Vector(
      Vector(MovementStatus.Moving, MovementStatus.Waiting, MovementStatus.Waiting),
      Vector(MovementStatus.Moving, MovementStatus.Moving, MovementStatus.Waiting),
      Vector.fill(3)(MovementStatus.Moving),
      Vector.fill(3)(MovementStatus.Arrived)
    )
    sharedCosts shouldBe Vector(1280L, 1280L, 1448L)
    privateCosts shouldBe sharedCosts
  }

  it should "lead a crowd across chunks to its goal at the cost of the route through chunk entrances" in {
    val random = Random(29L)
    val walkable = MapContent.rowMajor(mapSize).filter(terrainOf(_) != Rock)
    val starts = Vector.fill(16)(walkable(random.nextInt(walkable.size))).distinct.map(at => (at.x, at.y))
    val module = Pilgrims(starts = starts)
    val simulation = create(module = module, content = maze)
    val walks = mutable.TreeMap.empty[EntityId, Vector[TileCoordinate]]
    (0 until 120).foreach { _ =>
      simulation.step()
      record(simulation = simulation, walks = walks)
    }
    val registry = MovementRegistry(
      movementLayers = module.movementLayers,
      costProfiles = module.costProfiles,
      moduleTransitions = module.transitions,
      tileLayers = LayerRegistry(Ground.layers),
      registry = EntityTypeRegistry(module.entityTypes)
    )
    val oracle = GridOracle(
      size = mapSize,
      classOf = terrainOf,
      heightOf = _ => 0,
      passageAt = _ => false,
      costs = registry.costs(0)(0)
    )
    val distances = oracle.distancesToward(tile(40, 20))
    def distanceOf(at: TileCoordinate): Long = distances(at.y * mapSize.width + at.x)
    val entries = entriesOf(simulation)

    entries.size shouldBe starts.size
    entries.values.count(_.status == MovementStatus.Arrived) should be > 10
    entries.values.foreach { entry =>
      val walk = walks(entry.entity)
      withClue(s"pilgrim [${entry.entity.value}] from [${walk.head.x}, ${walk.head.y}]: ") {
        if (distanceOf(walk.head) == Long.MaxValue) {
          entry.status shouldBe MovementStatus.Failed
        } else {
          entry.status shouldBe MovementStatus.Arrived
          walk.last shouldBe tile(40, 20)
          val costs = walk.zip(walk.tail).map((from, to) => oracle.movesFrom(from).find(_.to == to).map(_.cost.toLong))
          costs.forall(_.isDefined) shouldBe true
          costs.flatten.sum shouldBe distanceOf(walk.head)
        }
      }
    }
  }

  it should "turn shared walkers at their next tile after the map changes and fail them once they are cut off" in {
    val module = Pilgrims(
      starts = Vector((2, 2), (2, 16), (16, 28), (18, 30)),
      shrine = tile(40, 16),
      speed = 362,
      walls = SortedMap(3L -> (0 to 30).toVector.map(y => (24, y)), 15L -> Vector((24, 31)))
    )
    val simulation = create(module = module, content = open)
    val walks = mutable.TreeMap.empty[EntityId, Vector[TileCoordinate]]
    val statuses = (0 until 60).toVector.map { _ =>
      simulation.step()
      record(simulation = simulation, walks = walks)
      entriesOf(simulation).values.toVector.map(_.status)
    }
    val crossed = walks.values.toVector.map(_.exists(_.x > 24))

    crossed shouldBe Vector(false, false, true, true)
    statuses(15) shouldBe Vector(MovementStatus.Moving, MovementStatus.Moving, MovementStatus.Moving, MovementStatus.Moving)
    statuses(16).take(2) shouldBe Vector(MovementStatus.Failed, MovementStatus.Failed)
    statuses.last shouldBe Vector(MovementStatus.Failed, MovementStatus.Failed, MovementStatus.Arrived, MovementStatus.Arrived)
    walks.values.toVector.drop(2).map(walk => (walk.contains(tile(24, 31)), walk.last)) shouldBe
      Vector.fill(2)((true, tile(40, 16)))
    walks.values.toVector.flatten.filter(_.x == 24).distinct shouldBe Vector(tile(24, 31))
  }

  it should "route walkers off a tile they cannot enter across the border of its chunk, on shared and private routes" in {
    val boxed = contentOf(at => if (at.x >= 13 && at.x <= 15 && at.y >= 4 && at.y <= 6) Rock else Grass)
    def run(shared: Boolean): (MovementStatus, TileCoordinate) = {
      val simulation = create(module = Pilgrims(starts = Vector((15, 5)), shrine = tile(20, 5), shared = shared), content = boxed)
      (0 until 12).foreach(_ => simulation.step())
      val entry = entriesOf(simulation).values.head
      (entry.status, tileOf(entry.location))
    }

    run(shared = true) shouldBe (MovementStatus.Arrived, tile(20, 5))
    run(shared = false) shouldBe (MovementStatus.Arrived, tile(20, 5))
  }

  it should "replan instead of cutting a corner that becomes blocked in a chunk its path does not cross" in {
    val module =
      Pilgrims(starts = Vector((12, 12)), shrine = tile(20, 20), shared = false, walls = SortedMap(1L -> Vector((16, 15))))
    val simulation = create(module = module, content = open)
    val walks = mutable.TreeMap.empty[EntityId, Vector[TileCoordinate]]
    simulation.step()
    val planned = entriesOf(simulation).values.head.path.map(tileOf)
    (1 until 30).foreach { _ =>
      simulation.step()
      record(simulation = simulation, walks = walks)
    }
    val walk = walks.values.head

    planned shouldBe (12 to 20).toVector.map(index => tile(index, index))
    walk.containsSlice(Vector(tile(15, 15), tile(16, 16))) shouldBe false
    (walk.last, entriesOf(simulation).values.head.status) shouldBe (tile(20, 20), MovementStatus.Arrived)
  }

  it should "follow shared and private routes identically after every restore while the map changes" in {
    val continuous = create(module = roaming(), content = maze, partitions = 2)
    val random = Random(31L)
    var statistics = Map("shared" -> 0, "private" -> 0, "arrived" -> 0, "failed" -> 0)
    def count(key: String): Unit = statistics = statistics.updated(key, statistics(key) + 1)

    (0 until 60).foreach { tick =>
      val previous = entriesOf(continuous)
      val rebuilt = Simulation.restore(module = roaming(), state = continuous.snapshot(), settings = settings(2))
      val actions = churnAction(random = random, tick = tick)
      submit(rebuilt, actions*) shouldBe submit(continuous, actions*)
      Vector(continuous, rebuilt).foreach(_.step())

      withClue(s"tick [$tick]: ") {
        rebuilt.snapshot() shouldBe continuous.snapshot()
        entriesOf(continuous).values.foreach { entry =>
          val at = Goal.ToTile(layer = SimulationFlowSpec.Field.name, tile = tileOf(entry.location))
          if (entry.shared && entry.status == MovementStatus.Moving) {
            entry.path.size shouldBe 2
            entry.path.head shouldBe entry.location
            count("shared")
          }
          if (!entry.shared && entry.status == MovementStatus.Moving) count("private")
          if (previous.get(entry.entity).exists(last => last.shared && last.goal.contains(at))) count("arrived")
          if (entry.shared && entry.status == MovementStatus.Failed) count("failed")
        }
      }
    }

    statistics.filter(_._2 == 0) shouldBe Map.empty
  }

  it should "follow shared routes identically for every partition count" in {
    (1 to 4).map(churned).distinct.size shouldBe 1
  }

  it should "reject shared routes to entities and to tiles of other layers" in {
    Misuse.values.foreach { misuse =>
      val simulation = create(module = Pilgrims(starts = Vector((1, 1)), misuse = Some(misuse)), content = open)
      withClue(s"misuse [$misuse]: ") {
        an[IllegalArgumentException] should be thrownBy simulation.step()
      }
    }
  }

  private def roaming(): Pilgrims =
    Pilgrims(starts = Vector((2, 2), (5, 30), (12, 14), (20, 3), (26, 28), (30, 18), (35, 6), (44, 30), (46, 2)), roaming = true)

  private def churnAction(random: Random, tick: Int): Vector[CoreAction] = {
    def any(): TileCoordinate = tile(random.nextInt(mapSize.width), random.nextInt(mapSize.height))
    tick % 3 match {
      case 0 => Vector(CoreAction.Place(entityType = "pilgrims.cairn", origin = any(), orientation = None))
      case 1 => Vector(CoreAction.Place(entityType = "pilgrims.plank", origin = any(), orientation = None))
      case _ => Vector(CoreAction.Demolish(TileRectangle(origin = any(), width = 4, height = 4)))
    }
  }

  private def churned(partitions: Int): SimulationState = {
    val simulation = create(module = roaming(), content = maze, partitions = partitions)
    val random = Random(31L)
    (0 until 60).foreach { tick =>
      submit(simulation, churnAction(random = random, tick = tick)*): Unit
      simulation.step()
    }
    simulation.snapshot()
  }

  private def record(simulation: Simulation, walks: mutable.TreeMap[EntityId, Vector[TileCoordinate]]): Unit =
    entriesOf(simulation).values.foreach { entry =>
      val at = tileOf(entry.location)
      walks(entry.entity) = walks.get(entry.entity).fold(Vector(at))(walk => if (walk.last == at) walk else walk :+ at)
    }

  private def tileOf(step: Int): TileCoordinate =
    tile(step % mapSize.width, step / mapSize.width)

  private def lengthOf(walk: Vector[TileCoordinate]): Long =
    walk
      .zip(walk.tail)
      .map((from, to) => if (Math.abs(from.x - to.x) + Math.abs(from.y - to.y) == 1) Movement.Straight else Movement.Diagonal)
      .map(_.toLong)
      .sum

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

  private def create(module: Pilgrims, content: MapContent, partitions: Int = 1): Simulation =
    Simulation.create(
      module = module,
      seed = 11L,
      spaces = Seq(SpaceId(0)),
      settings = settings(partitions),
      maps = SortedMap(SpaceId(0) -> content)
    )

  private def entriesOf(simulation: Simulation): SortedMap[EntityId, SimulationState.MovementEntry] =
    SortedMap.from(
      simulation.snapshot().spaces.head.movement.getOrElse(fail("No movement state")).entries.map(entry => entry.entity -> entry)
    )
}

object SimulationFlowSpec {
  val mapSize: MapSize = MapSize(width = 48, height = 32)

  val Grass: Int = 1
  val Marsh: Int = 2
  val Rock: Int = 3
  val Ramp: Int = 4

  object Ground extends TileLayers {
    val terrain: TileLayer.OfInt = intLayer("pilgrims.terrain")
  }

  val Field: MovementLayer = MovementLayer(
    name = "pilgrims.field",
    kind = MovementLayer.Kind.Grid,
    classes = Vector("grass", "marsh", "rock", "ramp"),
    terrain = Some(Ground.terrain)
  )
  val Pond: MovementLayer = MovementLayer(name = "pilgrims.pond", kind = MovementLayer.Kind.Grid, classes = Vector("water"))
  val Walking: CostProfile = CostProfile(
    name = "pilgrims.walking",
    layers = Vector(
      CostProfile.Layer(
        layer = Field.name,
        weights = Vector(CostProfile.Weight("grass", 1), CostProfile.Weight("marsh", 3), CostProfile.Weight("ramp", 2)),
        ramps = Vector("ramp")
      )
    ),
    maxStep = 1
  )
  val Wander: RandomPurpose = RandomPurpose("pilgrims.wander")
  val Shrines: Vector[TileCoordinate] = Vector(tile(40, 16), tile(8, 24), tile(30, 4), tile(44, 28))
  val Painted: Vector[Int] = Vector(Grass, Grass, Marsh, Rock, Ramp)

  def tile(x: Int, y: Int): TileCoordinate = TileCoordinate(x = x, y = y)

  def terrainOf(at: TileCoordinate): Int =
    if (Math.max(Math.abs(at.x - 44), Math.abs(at.y - 28)) == 1) Rock
    else if (at.x == 16 && at.y < 28) Rock
    else if (at.y == 24 && at.x >= 24 && at.x != 30 && at.x != 31) Rock
    else if (at.y >= 10 && at.y <= 12 && at.x >= 20) Marsh
    else Grass

  def contentOf(terrain: TileCoordinate => Int): MapContent =
    MapContent
      .flat(mapSize)
      .copy(layers = Vector(ColumnState.IntValues("pilgrims.terrain", MapContent.rowMajor(mapSize).map(terrain))))

  val open: MapContent = contentOf(_ => Grass)
  val maze: MapContent = contentOf(terrainOf)

  enum Misuse {
    case EntityGoal, OtherLayer
  }

  abstract class Marker(typeName: String, movementClass: String)
      extends EntityType(
        name = typeName,
        phase = Phase.Terrain,
        placement = Some(
          Placement(
            variants = Vector(Placement.Variant(footprint = Footprint.rectangle(width = 1, height = 1))),
            surfaces = Vector(Placement.Surface(Field.name, movementClass))
          )
        )
      ) {
    override def update(context: EntityContext.Update): WakeRequest = WakeRequest.Never
  }

  final class Pilgrims(
    starts: Vector[(Int, Int)],
    shrine: TileCoordinate = tile(40, 20),
    speed: Int = 256,
    shared: Boolean = true,
    roaming: Boolean = false,
    budget: Int = 1 << 20,
    walls: SortedMap[Long, Vector[(Int, Int)]] = SortedMap.empty,
    misuse: Option[Misuse] = None
  ) extends GameModule {
    object Cairn extends Marker(typeName = "pilgrims.cairn", movementClass = "rock")

    object Plank extends Marker(typeName = "pilgrims.plank", movementClass = "grass")

    object Pilgrim
        extends EntityType(
          name = "pilgrims.pilgrim",
          phase = Phase.Walkers,
          movement = Some(Movement(profile = Walking.name, speed = speed))
        ) {
      override def update(context: EntityContext.Update): WakeRequest = {
        val status = context.statusOf(context.self)
        if (roaming && status != MovementStatus.Waiting && status != MovementStatus.Moving) {
          val random = context.random(Wander)
          context.route(
            goal = Goal.ToTile(layer = Field.name, tile = Shrines(random.nextInt(Shrines.size))),
            priority = random.nextInt(2),
            shared = random.nextInt(4) > 0
          )
        } else if (!roaming && context.tick.value == 0L) {
          val goal = misuse match {
            case Some(Misuse.EntityGoal) => Goal.ToEntity(context.self)
            case Some(Misuse.OtherLayer) => Goal.ToTile(layer = Pond.name, tile = shrine)
            case None                    => Goal.ToTile(layer = Field.name, tile = shrine)
          }
          context.route(goal = goal, priority = 0, shared = shared)
        }
        WakeRequest.Never
      }
    }

    object Mason
        extends SimulationSystem[Vector[Int]](name = "pilgrims.mason", stage = SystemStage.End, cadence = 1L, offset = 0L) {
      override def compute(context: SystemView.Compute): Vector[Int] = {
        val random = context.random(Wander)
        Vector.fill(8)(random.nextInt(1 << 16))
      }

      override def commit(context: SystemView.Commit, result: Vector[Int]): Unit = {
        walls
          .get(context.tick.value)
          .foreach(_.foreach((x, y) => context.set(layer = Ground.terrain, tile = tile(x, y), value = Rock)))
        if (roaming) {
          (0 until 2).foreach { index =>
            context.set(
              layer = Ground.terrain,
              tile = tile(result(index * 2) % mapSize.width, result(index * 2 + 1) % mapSize.height),
              value = Painted(result(4 + index) % Painted.size)
            )
          }
          if (context.tick.value % 4L == 2L) {
            context.setHeight(tile(result(6) % mapSize.width, result(7) % mapSize.height), result(6) % 3)
          }
        }
      }
    }

    override val id: ModuleId = ModuleId("pilgrims")
    override val apiVersion: Int = EngineApi.Version
    override val schemaVersion: Int = 1
    override val behaviorVersion: Int = 1
    override val entityTypes: Seq[EntityType] = Seq(Cairn, Plank, Pilgrim)
    override val tileLayers: Seq[TileLayer] = Ground.layers
    override val areaEffects: Seq[AreaEffect] = Seq.empty
    override val movementLayers: Seq[MovementLayer] = Seq(Field, Pond)
    override val costProfiles: Seq[CostProfile] = Seq(Walking)
    override val transitions: Seq[Transition] = Seq.empty
    override val pathingSettings: PathingSettings = PathingSettings(budget = budget)
    override val placementConditions: Seq[PlacementCondition] = Seq.empty
    override val placementHandler: PlacementHandler = PlacementHandler.Free
    override val undoSettings: UndoSettings = UndoSettings.Disabled
    override val systems: Seq[SimulationSystem[?]] = Seq(Mason)
    override val eventHandlers: Seq[EventHandler] = Seq.empty
    override val actionHandlers: Seq[ActionHandler] = Seq.empty
    override val randomPurposes: Seq[RandomPurpose] = Seq(Wander)
    override val migrations: Seq[ModuleMigration] = Seq.empty

    override def initialize(context: SystemView.Setup): Unit =
      starts.foreach { (x, y) =>
        context.spawn(Pilgrim, WakeRequest.at(Tick(0L))) { spawned =>
          spawned.locate(layer = Field.name, tile = tile(x, y))
        }: Unit
      }
  }
}
