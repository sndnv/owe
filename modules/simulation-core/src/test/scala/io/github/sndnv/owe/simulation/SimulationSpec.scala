package io.github.sndnv.owe.simulation

import io.github.sndnv.owe.api.core.Fixed
import io.github.sndnv.owe.api.core.SpaceId
import io.github.sndnv.owe.api.core.Tick
import io.github.sndnv.owe.api.effect.AreaEffect
import io.github.sndnv.owe.api.entity.EntityContext
import io.github.sndnv.owe.api.entity.EntityId
import io.github.sndnv.owe.api.entity.EntityType
import io.github.sndnv.owe.api.entity.Message
import io.github.sndnv.owe.api.entity.Phase
import io.github.sndnv.owe.api.entity.WakeRequest
import io.github.sndnv.owe.api.entity.column.Column
import io.github.sndnv.owe.api.entity.column.ColumnWriter
import io.github.sndnv.owe.api.event.EventHandler
import io.github.sndnv.owe.api.input.ActionHandler
import io.github.sndnv.owe.api.input.ActionKind
import io.github.sndnv.owe.api.input.Command
import io.github.sndnv.owe.api.input.InputAction
import io.github.sndnv.owe.api.input.InputResult
import io.github.sndnv.owe.api.input.Outcome
import io.github.sndnv.owe.api.input.Payload
import io.github.sndnv.owe.api.input.PlayerId
import io.github.sndnv.owe.api.input.Rejection
import io.github.sndnv.owe.api.map.MapSize
import io.github.sndnv.owe.api.map.TileCoordinate
import io.github.sndnv.owe.api.map.TileLayer
import io.github.sndnv.owe.api.module.EngineApi
import io.github.sndnv.owe.api.module.GameModule
import io.github.sndnv.owe.api.module.ModuleId
import io.github.sndnv.owe.api.module.migration.ColumnState
import io.github.sndnv.owe.api.module.migration.EntityTypeState
import io.github.sndnv.owe.api.module.migration.ModuleMigration
import io.github.sndnv.owe.api.movement.CostProfile
import io.github.sndnv.owe.api.movement.MovementLayer
import io.github.sndnv.owe.api.movement.PathingSettings
import io.github.sndnv.owe.api.movement.Transition
import io.github.sndnv.owe.api.placement.Candidate
import io.github.sndnv.owe.api.placement.Condition
import io.github.sndnv.owe.api.placement.PlacementCondition
import io.github.sndnv.owe.api.placement.PlacementHandler
import io.github.sndnv.owe.api.placement.UndoSettings
import io.github.sndnv.owe.api.random.RandomPurpose
import io.github.sndnv.owe.api.system.SimulationSystem
import io.github.sndnv.owe.api.system.SystemView
import io.github.sndnv.owe.api.text.TextRef
import io.github.sndnv.owe.simulation.map.MapContent
import io.github.sndnv.owe.simulation.map.TestLayers
import io.github.sndnv.owe.simulation.tick.RunnerFixture.Note
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import scala.collection.immutable.SortedMap
import scala.collection.mutable

class SimulationSpec extends AnyFlatSpec with Matchers {
  import SimulationSpec.Accepting
  import SimulationSpec.TestModule
  import SimulationSpec.TestRejection

  "A Simulation" should "initialize every space once and step spaces in ascending order" in {
    val module = TestModule(initialWake = WakeRequest.at(Tick(0L)))
    val simulation = Simulation.create(module = module, seed = seed, spaces = Seq(SpaceId(1), SpaceId(0)), settings = settings)

    simulation.tick shouldBe Tick(0L)

    simulation.step()

    simulation.tick shouldBe Tick(1L)
    module.trace.toList shouldBe List("initialize 0", "initialize 1", "update 0 0 0 0", "update 0 1 1 0")
  }

  it should "reject inputs that fail the engine's checks" in {
    val simulation =
      Simulation.create(module = TestModule(), seed = seed, spaces = Seq(SpaceId(0), SpaceId(1)), settings = settings)
    val remote = EntityId(index = 1, generation = 0)

    val results = simulation.submit(
      Seq(
        input(sequence = 1L, kind = "build", space = 5),
        input(sequence = 2L, kind = "missing"),
        input(sequence = 3L, kind = "order"),
        input(sequence = 4L, kind = "build", target = Some(EntityId(index = 0, generation = 0))),
        input(sequence = 5L, kind = "order", target = Some(EntityId(index = 99, generation = 0))),
        input(sequence = 6L, kind = "order", target = Some(remote))
      )
    )

    results.map(_.outcome) shouldBe List(
      Rejection.Engine.UnknownSpace,
      Rejection.Engine.UnknownAction,
      Rejection.Engine.TargetRequired,
      Rejection.Engine.TargetNotAllowed,
      Rejection.Engine.TargetNotAlive,
      Rejection.Engine.TargetInOtherSpace
    ).map(Outcome.Rejected(_))
  }

  it should "return the rejections of module validation" in {
    val simulation = Simulation.create(module = TestModule(), seed = seed, spaces = Seq(SpaceId(0)), settings = settings)

    val results = simulation.submit(
      Seq(
        input(sequence = 1L, kind = "build", body = Seq.empty),
        input(sequence = 2L, kind = "order", target = Some(EntityId(index = 0, generation = 0)), body = Seq(0))
      )
    )

    results.map(_.outcome) shouldBe List(Outcome.Rejected(TestRejection("empty")), Outcome.Rejected(TestRejection("zero")))
  }

  it should "apply inputs by player, then sequence, each seeing the effects of the previous ones" in {
    val module = TestModule()
    val simulation = Simulation.create(module = module, seed = seed, spaces = Seq(SpaceId(0)), settings = settings)

    val results = simulation.submit(
      Seq(
        input(player = 1, sequence = 2L, kind = "build", body = Seq(3)),
        input(player = 0, sequence = 5L, kind = "build", body = Seq(1)),
        input(player = 1, sequence = 1L, kind = "build", body = Seq(2)),
        input(player = 2, sequence = 0L, kind = "build", body = Seq(4))
      )
    )

    results.map(result => (result.player.value, result.sequence, result.outcome)) shouldBe List(
      (0, 5L, Outcome.Accepted),
      (1, 1L, Outcome.Accepted),
      (1, 2L, Outcome.Accepted),
      (2, 0L, Outcome.Rejected(TestRejection("full")))
    )
    module.trace.filter(_.startsWith("build")).toList shouldBe List("build 1 -> 1", "build 2 -> 2", "build 3 -> 3")
  }

  it should "let untargeted inputs write, spawn and wake entities that update in the same tick" in {
    val module = TestModule()
    val simulation = Simulation.create(module = module, seed = seed, spaces = Seq(SpaceId(0)), settings = settings)

    simulation.submit(
      Seq(
        input(sequence = 1L, kind = "build", body = Seq(5)),
        input(sequence = 2L, kind = "rank", body = Seq(7)),
        input(sequence = 3L, kind = "alarm")
      )
    )
    simulation.step()

    module.trace.filter(_.startsWith("update")).toList shouldBe List("update 0 0 0 7", "update 0 0 1 7")
  }

  it should "deliver commands to their targets in phase 4, before entity messages" in {
    val module = TestModule()
    val simulation = Simulation.create(module = module, seed = seed, spaces = Seq(SpaceId(0)), settings = settings)
    val house = EntityId(index = 0, generation = 0)
    module.onUpdate = context => if (context.self != house) context.send(house, Note("hello"))

    simulation.submit(
      Seq(
        input(sequence = 7L, kind = "order", target = Some(house)),
        input(sequence = 1L, kind = "build", body = Seq(5))
      )
    )
    simulation.step()

    module.trace.filter(_.startsWith("receive")).toList shouldBe List(
      "receive 0 0 from -1: command 0/7",
      "receive 0 0 from 1: Note(hello)"
    )
  }

  it should "accept several batches of inputs before a step" in {
    val module = TestModule()
    val simulation = Simulation.create(module = module, seed = seed, spaces = Seq(SpaceId(0)), settings = settings)

    simulation.submit(Seq(input(sequence = 1L, kind = "build", body = Seq(1)))).map(_.outcome) shouldBe List(Outcome.Accepted)
    simulation.submit(Seq(input(sequence = 2L, kind = "build", body = Seq(2)))).map(_.outcome) shouldBe List(Outcome.Accepted)
    simulation.step()

    module.trace.filter(_.startsWith("update")).toList shouldBe List("update 0 0 1 0", "update 0 0 2 0")
  }

  it should "reject inputs for other ticks" in {
    val simulation = Simulation.create(module = TestModule(), seed = seed, spaces = Seq(SpaceId(0)), settings = settings)

    an[IllegalArgumentException] should be thrownBy simulation.submit(Seq(input(sequence = 1L, kind = "build", tick = 1L)))
  }

  it should "reject duplicate inputs within a tick" in {
    val module = TestModule()
    val simulation = Simulation.create(module = module, seed = seed, spaces = Seq(SpaceId(0)), settings = settings)

    simulation.submit(
      Seq(input(sequence = 1L, kind = "build", body = Seq(3)), input(sequence = 1L, kind = "alarm"))
    ) shouldBe List(
      InputResult(player = PlayerId(0), sequence = 1L, outcome = Outcome.Accepted),
      InputResult(player = PlayerId(0), sequence = 1L, outcome = Outcome.Rejected(Rejection.Engine.DuplicateInput))
    )
    simulation.submit(Seq(input(sequence = 1L, kind = "build", body = Seq(4)))).map(_.outcome) shouldBe List(
      Outcome.Rejected(Rejection.Engine.DuplicateInput)
    )
    simulation.step()

    module.trace.filter(_.startsWith("build")).toList shouldBe List("build 3 -> 1")
    simulation.submit(Seq(input(sequence = 1L, kind = "build", body = Seq(5), tick = 1L))).map(_.outcome) shouldBe List(
      Outcome.Accepted
    )
  }

  it should "reject random draws for purposes the module does not declare" in {
    val module = TestModule(initialWake = WakeRequest.at(Tick(0L)))
    val simulation = Simulation.create(module = module, seed = seed, spaces = Seq(SpaceId(0)), settings = settings)
    module.onUpdate = context => module.trace += context.random(RandomPurpose("undeclared")).nextLong().toString

    an[IllegalArgumentException] should be thrownBy simulation.step()
  }

  it should "allow random draws for purposes the module declares" in {
    val module = TestModule(initialWake = WakeRequest.at(Tick(0L)))
    val simulation = Simulation.create(module = module, seed = seed, spaces = Seq(SpaceId(0)), settings = settings)
    module.onUpdate = context => module.trace += s"random ${context.random(RandomPurpose("module")).nextInt(10)}"

    simulation.step()

    module.trace.count(_.startsWith("random")) shouldBe 1
  }

  it should "let entities of a space be inspected between ticks" in {
    val module = TestModule()
    val simulation = Simulation.create(module = module, seed = seed, spaces = Seq(SpaceId(0), SpaceId(1)), settings = settings)
    val house = EntityId(index = 1, generation = 0)

    simulation.inspect(SpaceId(1))(view => (view.tick, view.count(module.House), view.typeOf(house))) shouldBe
      (Tick(0L), 1, module.House)
    an[IllegalArgumentException] should be thrownBy simulation.inspect(SpaceId(0))(_.typeOf(house))
    an[IllegalArgumentException] should be thrownBy simulation.inspect(SpaceId(2))(_.tick)
  }

  it should "reject invalid modules and spaces" in {
    def create(module: GameModule, spaces: Seq[SpaceId] = Seq(SpaceId(0))): Simulation =
      Simulation.create(module = module, seed = seed, spaces = spaces, settings = settings)

    an[IllegalArgumentException] should be thrownBy create(TestModule(targetVersion = EngineApi.Version + 1))
    an[IllegalArgumentException] should be thrownBy create(TestModule(schema = 0))
    an[IllegalArgumentException] should be thrownBy create(TestModule(behavior = 0))
    an[IllegalArgumentException] should be thrownBy create(TestModule(), spaces = Seq.empty)
    an[IllegalArgumentException] should be thrownBy create(TestModule(), spaces = Seq(SpaceId(0), SpaceId(0)))
    an[IllegalArgumentException] should be thrownBy create(TestModule(duplicateKind = true))
    an[IllegalArgumentException] should be thrownBy create(
      TestModule(purposes = Seq(RandomPurpose("same"), RandomPurpose("same")))
    )
    an[IllegalArgumentException] should be thrownBy create(TestModule(purposes = Seq(RandomPurpose("Aa"), RandomPurpose("BB"))))
    an[IllegalArgumentException] should be thrownBy create(TestModule(schema = 3, migrationSchemas = Seq(0)))
    an[IllegalArgumentException] should be thrownBy create(TestModule(schema = 3, migrationSchemas = Seq(3)))
    an[IllegalArgumentException] should be thrownBy create(TestModule(schema = 3, migrationSchemas = Seq(1, 1)))
    noException should be thrownBy create(TestModule(schema = 3, migrationSchemas = Seq(2, 1)))
    an[IllegalArgumentException] should be thrownBy create(TestModule(layers = TestLayers.layers.reverse))
    an[IllegalArgumentException] should be thrownBy create(TestModule(conditions = Seq(Accepting, Accepting)))
    an[IllegalArgumentException] should be thrownBy Simulation.create(
      module = TestModule(),
      seed = seed,
      spaces = Seq(SpaceId(0)),
      settings = settings,
      maps = SortedMap(
        SpaceId(0) -> MapContent.flat(MapSize(width = 3, height = 2)),
        SpaceId(1) -> MapContent.flat(MapSize(width = 3, height = 2))
      )
    )
    an[IllegalArgumentException] should be thrownBy Simulation.create(
      module = TestModule(layers = TestLayers.layers),
      seed = seed,
      spaces = Seq(SpaceId(0)),
      settings = settings,
      maps = SortedMap(SpaceId(0) -> MapContent.flat(MapSize(width = 3, height = 2)).copy(heights = Vector.empty))
    )
  }

  it should "load map content before running the module's setup" in {
    val module = TestModule(layers = TestLayers.layers)
    val mapSize = MapSize(width = 3, height = 2)
    val content = MapContent
      .generate(mapSize)(tile => tile.x + tile.y * 10)
      .copy(layers = Vector(ColumnState.IntValues("test.count", Vector(1, 2, 3, 4, 5, 6))))
    val corner = TileCoordinate(x = 2, y = 1)
    module.onInitialize = context => {
      module.trace += s"setup ${context.height(corner)} ${context.get(TestLayers.count, corner)}"
      context.setHeight(corner, 12)
      context.set(layer = TestLayers.count, tile = TileCoordinate(x = 0, y = 0), value = 9)
    }

    val simulation = Simulation.create(
      module = module,
      seed = seed,
      spaces = Seq(SpaceId(0)),
      settings = settings,
      maps = SortedMap(SpaceId(0) -> content)
    )

    module.trace.toList shouldBe List("initialize 0", "setup 12 6")
    simulation.snapshot().spaces(0).map shouldBe Some(
      SimulationState.SpaceMap(
        size = mapSize,
        heights = Vector(0, 1, 2, 10, 11, 12),
        layers = Vector(
          ColumnState.IntValues("test.count", Vector(9, 2, 3, 4, 5, 6)),
          ColumnState.FixedValues("test.rate", Vector.fill(6)(Fixed.fromInt(0))),
          ColumnState.LongValues("test.total", Vector.fill(6)(0L)),
          ColumnState.TickValues("test.since", Vector.fill(6)(Tick(0L))),
          ColumnState.EntityIdValues("test.owner", Vector.fill(6)(EntityId.Empty)),
          ColumnState.BooleanValues("test.open", Vector.fill(6)(false))
        ),
        versions = Vector(1L)
      )
    )
  }

  it should "give maps only to the spaces that have one" in {
    val simulation = Simulation.create(
      module = TestModule(layers = TestLayers.layers),
      seed = seed,
      spaces = Seq(SpaceId(0), SpaceId(1)),
      settings = settings,
      maps = SortedMap(SpaceId(1) -> MapContent.flat(MapSize(width = 3, height = 2)))
    )

    simulation.inspect(SpaceId(0))(_.mapSize) shouldBe None
    simulation.inspect(SpaceId(1))(_.mapSize) shouldBe Some(MapSize(width = 3, height = 2))
    simulation.snapshot().spaces.map(_.map.map(_.size)) shouldBe Vector(None, Some(MapSize(width = 3, height = 2)))
  }

  it should "reject spawns inside spawn initializers during setup" in {
    an[IllegalStateException] should be thrownBy Simulation.create(
      module = TestModule(nestedSpawn = true),
      seed = seed,
      spaces = Seq(SpaceId(0)),
      settings = settings
    )
  }

  private val seed = 1L
  private val settings = SimulationSettings(partitions = 2, wheelSize = 8, initialCapacity = 4)

  private def input(
    player: Int = 0,
    sequence: Long,
    kind: String,
    target: Option[EntityId] = None,
    body: Seq[Byte] = Seq(1),
    space: Int = 0,
    tick: Long = 0L
  ): InputAction =
    InputAction(
      tick = Tick(tick),
      player = PlayerId(player),
      sequence = sequence,
      space = SpaceId(space),
      payload = Payload.Module(kind = ActionKind(kind), target = target, body = IArray.from(body))
    )
}

object SimulationSpec {
  final case class TestRejection(reason: String) extends Rejection {
    override def text: TextRef = TextRef(key = "test.rejection")
  }

  object Accepting extends PlacementCondition {
    override val name: String = "test.accepting"
    override val cost: Condition.Cost = Condition.Cost.Constant

    override def check(view: SystemView, candidate: Candidate, planned: Vector[Candidate]): Boolean = true
  }

  final class TestModule(
    initialWake: WakeRequest = WakeRequest.Never,
    targetVersion: Int = EngineApi.Version,
    schema: Int = 1,
    behavior: Int = 1,
    purposes: Seq[RandomPurpose] = Seq(RandomPurpose("module")),
    duplicateKind: Boolean = false,
    migrationSchemas: Seq[Int] = Seq.empty,
    nestedSpawn: Boolean = false,
    layers: Seq[TileLayer] = Seq.empty,
    conditions: Seq[PlacementCondition] = Seq.empty
  ) extends GameModule {
    val trace: mutable.ListBuffer[String] = mutable.ListBuffer.empty
    var onUpdate: EntityContext.Update => Unit = _ => ()
    var onInitialize: SystemView.Setup => Unit = _ => ()

    object House extends EntityType(name = "module.house", phase = Phase.Buildings) {
      val value: Column.OfInt = intColumn("value")
      val level: Column.OfInt = intColumn("level", ColumnWriter.Systems)

      override def update(context: EntityContext.Update): WakeRequest = {
        trace += s"update ${context.tick.value} ${context.space.value} ${context.self.index} ${context.get(level)}"
        onUpdate(context)
        WakeRequest.Never
      }

      override def receive(context: EntityContext.Receive, source: EntityId, message: Message): Unit = {
        val description = message match {
          case Command(action) => s"command ${action.player.value}/${action.sequence}"
          case other           => other.toString
        }
        trace += s"receive ${context.tick.value} ${context.self.index} from ${source.index}: $description"
      }
    }

    object Build extends ActionHandler.Untargeted {
      override val kind: ActionKind = ActionKind("build")

      override def validate(context: SystemView, action: InputAction): Option[Rejection] =
        if (content(action).isEmpty) Some(TestRejection("empty"))
        else if (context.count(House) >= 4) Some(TestRejection("full"))
        else None

      override def apply(context: SystemView.Commit, action: InputAction): Unit = {
        val value = content(action).head.toInt
        val id = context.spawn(House, WakeRequest.at(context.tick))(_.set(House.value, value))
        trace += s"build $value -> ${id.index}"
      }
    }

    object Order extends ActionHandler.Targeted {
      override val kind: ActionKind = ActionKind("order")

      override def validate(context: SystemView, action: InputAction): Option[Rejection] =
        if (content(action).headOption.contains(0: Byte)) Some(TestRejection("zero")) else None
    }

    object Alarm extends ActionHandler.Untargeted {
      override val kind: ActionKind = ActionKind("alarm")

      override def validate(context: SystemView, action: InputAction): Option[Rejection] = None

      override def apply(context: SystemView.Commit, action: InputAction): Unit =
        context.foreach(House)(context.wake)
    }

    object Rank extends ActionHandler.Untargeted {
      override val kind: ActionKind = ActionKind("rank")

      override def validate(context: SystemView, action: InputAction): Option[Rejection] = None

      override def apply(context: SystemView.Commit, action: InputAction): Unit =
        context.foreach(House)(house => context.set(column = House.level, entity = house, value = content(action).head.toInt))
    }

    override val id: ModuleId = ModuleId("test")
    override val apiVersion: Int = targetVersion
    override val schemaVersion: Int = schema
    override val behaviorVersion: Int = behavior
    override val entityTypes: Seq[EntityType] = Seq(House)
    override val tileLayers: Seq[TileLayer] = layers
    override val areaEffects: Seq[AreaEffect] = Seq.empty
    override val movementLayers: Seq[MovementLayer] = Seq.empty
    override val costProfiles: Seq[CostProfile] = Seq.empty
    override val transitions: Seq[Transition] = Seq.empty
    override val pathingSettings: PathingSettings = PathingSettings.Disabled
    override val placementConditions: Seq[PlacementCondition] = conditions
    override val placementHandler: PlacementHandler = PlacementHandler.Free
    override val undoSettings: UndoSettings = UndoSettings.Disabled
    override val systems: Seq[SimulationSystem[?]] = Seq.empty
    override val eventHandlers: Seq[EventHandler] = Seq.empty
    override val actionHandlers: Seq[ActionHandler] =
      Seq(Build, Order, Alarm, Rank) ++ (if (duplicateKind) Seq(Build) else Seq.empty)
    override val randomPurposes: Seq[RandomPurpose] = purposes
    override val migrations: Seq[ModuleMigration] = migrationSchemas.map { schema =>
      new ModuleMigration {
        override val fromSchema: Int = schema
        override def migrate(entityTypes: Vector[EntityTypeState]): Vector[EntityTypeState] = entityTypes
      }
    }

    override def initialize(context: SystemView.Setup): Unit = {
      trace += s"initialize ${context.space.value}"
      context.spawn(House, initialWake) { _ =>
        if (nestedSpawn) context.spawn(House, initialWake)(_ => ()): Unit
      }: Unit
      onInitialize(context)
    }

    private def content(action: InputAction): IArray[Byte] =
      action.payload match {
        case Payload.Module(_, _, body) => body
        case Payload.Core(_)            => IArray.empty[Byte]
      }
  }
}
