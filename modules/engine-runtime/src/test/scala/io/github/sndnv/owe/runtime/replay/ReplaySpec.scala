package io.github.sndnv.owe.runtime.replay

import com.google.protobuf.ByteString
import io.github.sndnv.owe.api.core.SpaceId
import io.github.sndnv.owe.api.core.Tick
import io.github.sndnv.owe.api.entity.EntityId
import io.github.sndnv.owe.api.input.CoreAction
import io.github.sndnv.owe.api.input.InputAction
import io.github.sndnv.owe.api.input.Outcome
import io.github.sndnv.owe.api.input.Payload
import io.github.sndnv.owe.api.input.PlayerId
import io.github.sndnv.owe.api.input.Routing
import io.github.sndnv.owe.api.map.MapSize
import io.github.sndnv.owe.api.map.Orientation
import io.github.sndnv.owe.api.map.TileCoordinate
import io.github.sndnv.owe.api.map.TileRectangle
import io.github.sndnv.owe.game.testbed.TestbedActions
import io.github.sndnv.owe.game.testbed.TestbedModule
import io.github.sndnv.owe.protocol.replay.ChecksumRecord
import io.github.sndnv.owe.protocol.replay.CorePayload
import io.github.sndnv.owe.protocol.replay.DemolishAction
import io.github.sndnv.owe.protocol.replay.InputBatch
import io.github.sndnv.owe.protocol.replay.InputRecord
import io.github.sndnv.owe.protocol.replay.PlaceAction
import io.github.sndnv.owe.protocol.replay.PlaceAreaAction
import io.github.sndnv.owe.protocol.replay.PlaceLineAction
import io.github.sndnv.owe.protocol.replay.Replay
import io.github.sndnv.owe.protocol.save.SaveHeader
import io.github.sndnv.owe.runtime.save.SaveFormat
import io.github.sndnv.owe.runtime.save.SaveScenarios
import io.github.sndnv.owe.runtime.verification.Divergence
import io.github.sndnv.owe.runtime.verification.Hidden
import io.github.sndnv.owe.runtime.verification.Sheds
import io.github.sndnv.owe.simulation.Simulation
import io.github.sndnv.owe.simulation.map.MapContent
import org.scalatest.Assertion
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import scala.collection.immutable.SortedMap

class ReplaySpec extends AnyFlatSpec with Matchers {
  "A replay" should "reproduce the recorded run" in {
    val replay = recorded(ticks = 63)

    replay.checksums.map(_.tick) shouldBe ((5L to 60L by 5L) :+ 63L)
    replay.batches.map(_.tick) shouldBe Seq(10L, 10L)
    replay.end shouldBe 63L
    run(replay) shouldBe None
  }

  it should "keep input batches apart" in {
    val replay = recorded(ticks = 20)
    val merged = InputBatch(tick = 10L, inputs = replay.batches.flatMap(_.inputs))

    run(replay.copy(batches = Seq(merged))) shouldBe Some(Divergence(Tick(15L), Vector("entity-type/testbed.city")))
  }

  it should "be recorded without any steps" in {
    val simulation = Simulation.create(
      module = TestbedModule(clusters = 1),
      seed = 3L,
      spaces = Seq(space),
      settings = SaveScenarios.settings
    )
    val recorder = ReplayRecorder(format = SaveFormat.Current, simulation = simulation, interval = 5L)

    recorder.replay(simulation)
    val replay = recorder.replay(simulation)

    replay.checksums.map(_.tick) shouldBe Seq(0L)
    run(replay) shouldBe None
  }

  it should "convert inputs with and without targets" in {
    val actions = Seq(
      TestbedActions.boost(
        tick = Tick(7L),
        player = PlayerId(2),
        sequence = 9L,
        space = SpaceId(1),
        farm = EntityId(index = 4, generation = 1)
      ),
      TestbedActions.setTax(tick = Tick(7L), player = PlayerId(3), sequence = 10L, space = SpaceId(2), percent = 15)
    )

    actions.foreach { action =>
      val record = ReplayRecords.toRecord(action)
      val restored = ReplayRecords.toAction(Tick(7L), record)

      describe(restored) shouldBe describe(action)
      ReplayRecords.toRecord(restored) shouldBe record
    }
  }

  it should "convert core actions" in {
    val actions = Seq(
      CoreAction.Place(
        entityType = "sheds.shed",
        origin = TileCoordinate(x = 3, y = 4),
        orientation = Some(Orientation.Mirrored90)
      ),
      CoreAction.Place(entityType = "sheds.shed", origin = TileCoordinate(x = 3, y = 4), orientation = None),
      CoreAction.Place(
        entityType = "sheds.shed",
        origin = TileCoordinate(x = 3, y = 4),
        orientation = None,
        slot = Some(CoreAction.Slot(EntityId(index = 2, generation = 1), 1))
      ),
      CoreAction.PlaceLine(
        entityType = "sheds.shed",
        from = TileCoordinate(x = 3, y = 4),
        to = TileCoordinate(x = 7, y = 1),
        routing = Routing.Straight
      ),
      CoreAction.PlaceLine(
        entityType = "sheds.shed",
        from = TileCoordinate(x = 3, y = 4),
        to = TileCoordinate(x = 7, y = 1),
        routing = Routing.LShape
      ),
      CoreAction.PlaceLine(
        entityType = "sheds.shed",
        from = TileCoordinate(x = 3, y = 4),
        to = TileCoordinate(x = 7, y = 1),
        routing = Routing.Pathfind
      ),
      CoreAction.PlaceArea(
        entityType = "sheds.shed",
        area = TileRectangle(origin = TileCoordinate(x = 2, y = 3), width = 4, height = 5)
      ),
      CoreAction.Demolish(TileRectangle(origin = TileCoordinate(x = 1, y = 2), width = 3, height = 4)),
      CoreAction.Undo(5L)
    ).map(core =>
      InputAction(tick = Tick(7L), player = PlayerId(2), sequence = 9L, space = SpaceId(1), payload = Payload.Core(core))
    )

    actions.foreach { action =>
      ReplayRecords.toAction(Tick(7L), ReplayRecords.toRecord(action)) shouldBe action
    }
  }

  it should "reject invalid core actions" in {
    def record(action: CorePayload.Action): InputRecord =
      InputRecord(player = 0, sequence = 1L, space = 0, payload = InputRecord.Payload.Core(CorePayload(action)))

    an[IllegalArgumentException] should be thrownBy ReplayRecords.toAction(Tick(1L), record(CorePayload.Action.Empty))
    an[IllegalArgumentException] should be thrownBy ReplayRecords.toAction(
      Tick(1L),
      record(CorePayload.Action.Place(PlaceAction(`type` = "sheds.shed", x = 1, y = 1, orientation = Some(8))))
    )
    an[IllegalArgumentException] should be thrownBy ReplayRecords.toAction(
      Tick(1L),
      record(CorePayload.Action.Demolish(DemolishAction(x = 1, y = 1, width = 0, height = 1)))
    )
    Seq(-1, 3).foreach { routing =>
      an[IllegalArgumentException] should be thrownBy ReplayRecords.toAction(
        Tick(1L),
        record(
          CorePayload.Action.PlaceLine(
            PlaceLineAction(`type` = "sheds.shed", fromX = 1, fromY = 1, toX = 2, toY = 1, routing = routing)
          )
        )
      )
    }
    an[IllegalArgumentException] should be thrownBy ReplayRecords.toAction(
      Tick(1L),
      record(CorePayload.Action.PlaceArea(PlaceAreaAction(`type` = "sheds.shed", x = 1, y = 1, width = 1, height = 0)))
    )
  }

  it should "replay recorded core actions" in {
    val module = Sheds()
    val simulation = Simulation.create(
      module = module,
      seed = 1L,
      spaces = Seq(space),
      settings = SaveScenarios.settings,
      maps = SortedMap(space -> MapContent.flat(MapSize(width = 8, height = 8)))
    )
    val recorder = ReplayRecorder(format = SaveFormat.Current, simulation = simulation, interval = 3L)
    val undone = (0 until 12).flatMap { tick =>
      def input(sequence: Long, action: CoreAction): InputAction =
        InputAction(
          tick = Tick(tick.toLong),
          player = PlayerId(0),
          sequence = sequence,
          space = space,
          payload = Payload.Core(action)
        )
      val inputs = Seq(
        input(
          1L,
          CoreAction.Place(entityType = "sheds.shed", origin = TileCoordinate(x = tick % 7, y = tick / 2), orientation = None)
        )
      ) ++
        Option.when(tick == 8)(
          input(2L, CoreAction.Demolish(TileRectangle(origin = TileCoordinate(x = 0, y = 0), width = 3, height = 3)))
        ) ++
        Option.when(tick == 9)(
          input(
            3L,
            CoreAction.PlaceLine(
              entityType = "sheds.shed",
              from = TileCoordinate(x = 0, y = 7),
              to = TileCoordinate(x = 7, y = 5),
              routing = Routing.LShape
            )
          )
        ) ++
        Option.when(tick == 10)(
          input(
            4L,
            CoreAction.PlaceArea(
              entityType = "sheds.shed",
              area = TileRectangle(origin = TileCoordinate(x = 5, y = 0), width = 3, height = 3)
            )
          )
        ) ++
        Option.when(tick == 9 || tick == 11)(input(5L, CoreAction.Undo(if (tick == 9) 2L else 1L)))
      val results = simulation.submit(inputs)
      recorder.submitted(inputs, results)
      simulation.step()
      recorder.stepped(simulation)
      results.filter(_.sequence == 5L).map(_.outcome)
    }
    val replay = recorder.replay(simulation)

    undone shouldBe Vector(Outcome.Accepted, Outcome.Accepted)
    replay.batches.flatMap(_.inputs).count(_.payload.isCore) shouldBe 17
    simulation.inspect(space)(_.count(module.Shed)) should be > 0
    ReplayRunner.run(
      replay = replay,
      format = SaveFormat.Current,
      module = () => Sheds(),
      settings = SaveScenarios.settings
    ) shouldBe None
    ReplayRunner.run(
      replay = replay,
      format = SaveFormat.Current,
      module = () => Sheds(),
      settings = SaveScenarios.settings,
      heavyInterval = Some(4L)
    ) shouldBe None
    ReplayRunner.run(
      replay = replay,
      format = SaveFormat.Current,
      module = () => Sheds(shedWidth = 3),
      settings = SaveScenarios.settings
    ) should not be None
  }

  it should "reject invalid replays" in {
    val replay = recorded(ticks = 20)
    val values = replay.checksums.head.values

    rejects(replay.copy(end = -1L))
    rejects(replay.copy(batches = replay.batches :+ InputBatch(tick = 20L)))
    rejects(replay.copy(batches = Seq(InputBatch(tick = 12L), InputBatch(tick = 10L))))
    rejects(replay.copy(batches = Seq(InputBatch(tick = 10L, inputs = Seq(InputRecord(player = 0, sequence = 1L, space = 0))))))
    rejects(replay.copy(checksums = replay.checksums.map(_.copy(values = Seq(1L)))))
    rejects(replay.copy(checksums = replay.checksums :+ ChecksumRecord(tick = 25L, values = values)))
    rejects(replay.copy(checksums = Seq.empty))
    rejects(replay.copy(checksums = replay.checksums.dropRight(1)))
    rejects(replay.copy(initial = replay.initial.map(save => save.copy(header = save.header.map(_.copy(engineBehavior = 0))))))
  }

  it should "name the behavior changes that require re-recording it" in {
    val replay = recorded(ticks = 5)
    def withHeader(update: SaveHeader => SaveHeader): Replay =
      replay.copy(initial = replay.initial.map(save => save.copy(header = save.header.map(update))))
    val prefix = "requirement failed: The replay was recorded under other behavior and must be re-recorded: "

    the[IllegalArgumentException] thrownBy run(withHeader(_.copy(engineBehavior = 0))) should have message
      s"${prefix}engine behavior [0] is now [${Simulation.BehaviorVersion}]"
    the[IllegalArgumentException] thrownBy run(withHeader(_.copy(moduleBehavior = 0))) should have message
      s"${prefix}module behavior [0] is now [1]"
    the[IllegalArgumentException] thrownBy ReplayRunner.run(
      replay = replay,
      format = SaveFormat.Current.withConfigHash(ByteString.copyFromUtf8("other")),
      module = () => TestbedModule(clusters = 1),
      settings = SaveScenarios.settings
    ) should have message s"${prefix}config hash differs"
  }

  it should "reject recordings whose subsystems change" in {
    val simulation = Simulation.create(
      module = TestbedModule(clusters = 1),
      seed = 3L,
      spaces = Seq(space),
      settings = SaveScenarios.settings
    )
    val recorder = ReplayRecorder(format = SaveFormat.Current, simulation = simulation, interval = 1L)

    an[IllegalArgumentException] should be thrownBy recorder.stepped(SaveScenarios.crates())
    an[IllegalArgumentException] should be thrownBy ReplayRecorder(
      format = SaveFormat.Current,
      simulation = simulation,
      interval = 0L
    )
  }

  it should "continue on the copies loaded by heavy mode" in {
    val simulation = Simulation.create(module = Hidden(), seed = 1L, spaces = Seq(space), settings = SaveScenarios.settings)
    val recorder = ReplayRecorder(format = SaveFormat.Current, simulation = simulation, interval = 5L)
    (0 until 30).foreach { _ =>
      recorder.submitted(Seq.empty, Seq.empty)
      simulation.step()
      recorder.stepped(simulation)
    }
    val replay = recorder.replay(simulation)

    ReplayRunner.run(
      replay = replay,
      format = SaveFormat.Current,
      module = () => Hidden(),
      settings = SaveScenarios.settings
    ) shouldBe None
    ReplayRunner.run(
      replay = replay,
      format = SaveFormat.Current,
      module = () => Hidden(),
      settings = SaveScenarios.settings,
      heavyInterval = Some(10L)
    ) shouldBe
      Some(Divergence(Tick(15L), Vector("entity-type/hidden.counter")))
  }

  private val space = SaveScenarios.space

  private def recorded(ticks: Int): Replay = {
    val simulation = Simulation.create(
      module = TestbedModule(clusters = 1),
      seed = 3L,
      spaces = Seq(space),
      settings = SaveScenarios.settings
    )
    val recorder = ReplayRecorder(format = SaveFormat.Current, simulation = simulation, interval = 5L)
    (0 until ticks).foreach { tick =>
      if (tick == 10)
        Seq(
          Seq(TestbedActions.setTax(tick = Tick(10L), player = PlayerId(0), sequence = 2L, space = space, percent = 30)),
          Seq(TestbedActions.setTax(tick = Tick(10L), player = PlayerId(0), sequence = 1L, space = space, percent = 10))
        ).foreach(batch => recorder.submitted(batch, simulation.submit(batch)))
      recorder.submitted(Seq.empty, Seq.empty)
      simulation.step()
      recorder.stepped(simulation)
    }
    recorder.replay(simulation)
  }

  private def run(replay: Replay): Option[Divergence] =
    ReplayRunner.run(
      replay = replay,
      format = SaveFormat.Current,
      module = () => TestbedModule(clusters = 1),
      settings = SaveScenarios.settings
    )

  private def rejects(replay: Replay): Assertion =
    an[IllegalArgumentException] should be thrownBy run(replay)

  private def describe(action: InputAction): (Tick, PlayerId, Long, SpaceId, String, Option[EntityId], Seq[Byte]) =
    action.payload match {
      case Payload.Module(kind, target, body) =>
        (action.tick, action.player, action.sequence, action.space, kind.name, target, body.toSeq)
      case Payload.Core(core) =>
        (action.tick, action.player, action.sequence, action.space, core.toString, None, Seq.empty)
    }
}
