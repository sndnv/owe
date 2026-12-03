package io.github.sndnv.owe.simulation

import io.github.sndnv.owe.api.core.SpaceId
import io.github.sndnv.owe.api.core.Tick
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
import io.github.sndnv.owe.api.module.EngineApi
import io.github.sndnv.owe.api.module.GameModule
import io.github.sndnv.owe.api.module.ModuleId
import io.github.sndnv.owe.api.module.migration.EntityTypeState
import io.github.sndnv.owe.api.module.migration.ModuleMigration
import io.github.sndnv.owe.api.random.RandomPurpose
import io.github.sndnv.owe.api.system.SimulationSystem
import io.github.sndnv.owe.api.system.SystemView
import io.github.sndnv.owe.simulation.tick.RunnerFixture.Note
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import scala.collection.mutable

class SimulationSpec extends AnyFlatSpec with Matchers {
  import SimulationSpec.TestModule
  import SimulationSpec.TestRejection

  "A Simulation" should "initialize every space once and step spaces in ascending order" in {
    val module = TestModule(initialWake = WakeRequest.at(Tick(0L)))
    val simulation = Simulation.create(module, seed, Seq(SpaceId(1), SpaceId(0)), settings)

    simulation.tick shouldBe Tick(0L)

    simulation.step()

    simulation.tick shouldBe Tick(1L)
    module.trace.toList shouldBe List("initialize 0", "initialize 1", "update 0 0 0 0", "update 0 1 1 0")
  }

  it should "reject inputs that fail the engine's checks" in {
    val simulation = Simulation.create(TestModule(), seed, Seq(SpaceId(0), SpaceId(1)), settings)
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
    val simulation = Simulation.create(TestModule(), seed, Seq(SpaceId(0)), settings)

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
    val simulation = Simulation.create(module, seed, Seq(SpaceId(0)), settings)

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
    val simulation = Simulation.create(module, seed, Seq(SpaceId(0)), settings)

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
    val simulation = Simulation.create(module, seed, Seq(SpaceId(0)), settings)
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
    val simulation = Simulation.create(module, seed, Seq(SpaceId(0)), settings)

    simulation.submit(Seq(input(sequence = 1L, kind = "build", body = Seq(1)))).map(_.outcome) shouldBe List(Outcome.Accepted)
    simulation.submit(Seq(input(sequence = 2L, kind = "build", body = Seq(2)))).map(_.outcome) shouldBe List(Outcome.Accepted)
    simulation.step()

    module.trace.filter(_.startsWith("update")).toList shouldBe List("update 0 0 1 0", "update 0 0 2 0")
  }

  it should "reject inputs for other ticks" in {
    val simulation = Simulation.create(TestModule(), seed, Seq(SpaceId(0)), settings)

    an[IllegalArgumentException] should be thrownBy simulation.submit(Seq(input(sequence = 1L, kind = "build", tick = 1L)))
  }

  it should "reject duplicate inputs within a tick" in {
    val module = TestModule()
    val simulation = Simulation.create(module, seed, Seq(SpaceId(0)), settings)

    simulation.submit(
      Seq(input(sequence = 1L, kind = "build", body = Seq(3)), input(sequence = 1L, kind = "alarm"))
    ) shouldBe List(
      InputResult(PlayerId(0), 1L, Outcome.Accepted),
      InputResult(PlayerId(0), 1L, Outcome.Rejected(Rejection.Engine.DuplicateInput))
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
    val simulation = Simulation.create(module, seed, Seq(SpaceId(0)), settings)
    module.onUpdate = context => module.trace += context.random(RandomPurpose("undeclared")).nextLong().toString

    an[IllegalArgumentException] should be thrownBy simulation.step()
  }

  it should "allow random draws for purposes the module declares" in {
    val module = TestModule(initialWake = WakeRequest.at(Tick(0L)))
    val simulation = Simulation.create(module, seed, Seq(SpaceId(0)), settings)
    module.onUpdate = context => module.trace += s"random ${context.random(RandomPurpose("module")).nextInt(10)}"

    simulation.step()

    module.trace.count(_.startsWith("random")) shouldBe 1
  }

  it should "let entities of a space be inspected between ticks" in {
    val module = TestModule()
    val simulation = Simulation.create(module, seed, Seq(SpaceId(0), SpaceId(1)), settings)
    val house = EntityId(index = 1, generation = 0)

    simulation.inspect(SpaceId(1))(view => (view.tick, view.count(module.House), view.typeOf(house))) shouldBe
      (Tick(0L), 1, module.House)
    an[IllegalArgumentException] should be thrownBy simulation.inspect(SpaceId(0))(_.typeOf(house))
    an[IllegalArgumentException] should be thrownBy simulation.inspect(SpaceId(2))(_.tick)
  }

  it should "reject invalid modules and spaces" in {
    def create(module: GameModule, spaces: Seq[SpaceId] = Seq(SpaceId(0))): Simulation =
      Simulation.create(module, seed, spaces, settings)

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
  }

  it should "reject spawns inside spawn initializers during setup" in {
    an[IllegalStateException] should be thrownBy Simulation.create(
      TestModule(nestedSpawn = true),
      seed,
      Seq(SpaceId(0)),
      settings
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
      Tick(tick),
      PlayerId(player),
      sequence,
      SpaceId(space),
      Payload.Module(ActionKind(kind), target, IArray.from(body))
    )
}

object SimulationSpec {
  final case class TestRejection(reason: String) extends Rejection

  final class TestModule(
    initialWake: WakeRequest = WakeRequest.Never,
    targetVersion: Int = EngineApi.Version,
    schema: Int = 1,
    behavior: Int = 1,
    purposes: Seq[RandomPurpose] = Seq(RandomPurpose("module")),
    duplicateKind: Boolean = false,
    migrationSchemas: Seq[Int] = Seq.empty,
    nestedSpawn: Boolean = false
  ) extends GameModule {
    val trace: mutable.ListBuffer[String] = mutable.ListBuffer.empty
    var onUpdate: EntityContext.Update => Unit = _ => ()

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
        context.foreach(House)(house => context.set(House.level, house, content(action).head.toInt))
    }

    override val id: ModuleId = ModuleId("test")
    override val apiVersion: Int = targetVersion
    override val schemaVersion: Int = schema
    override val behaviorVersion: Int = behavior
    override val entityTypes: Seq[EntityType] = Seq(House)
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
    }

    private def content(action: InputAction): IArray[Byte] =
      action.payload match {
        case Payload.Module(_, _, body) => body
      }
  }
}
