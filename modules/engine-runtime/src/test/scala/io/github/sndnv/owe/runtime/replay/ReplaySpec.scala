package io.github.sndnv.owe.runtime.replay

import io.github.sndnv.owe.api.core.SpaceId
import io.github.sndnv.owe.api.core.Tick
import io.github.sndnv.owe.api.entity.EntityId
import io.github.sndnv.owe.api.input.InputAction
import io.github.sndnv.owe.api.input.Payload
import io.github.sndnv.owe.api.input.PlayerId
import io.github.sndnv.owe.game.testbed.TestbedActions
import io.github.sndnv.owe.game.testbed.TestbedModule
import io.github.sndnv.owe.protocol.replay.ChecksumRecord
import io.github.sndnv.owe.protocol.replay.InputBatch
import io.github.sndnv.owe.protocol.replay.InputRecord
import io.github.sndnv.owe.protocol.replay.Replay
import io.github.sndnv.owe.runtime.save.SaveFormat
import io.github.sndnv.owe.runtime.save.SaveScenarios
import io.github.sndnv.owe.runtime.verification.Divergence
import io.github.sndnv.owe.runtime.verification.Hidden
import io.github.sndnv.owe.simulation.Simulation
import org.scalatest.Assertion
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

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
    val simulation = Simulation.create(TestbedModule(clusters = 1), seed = 3L, Seq(space), SaveScenarios.settings)
    val recorder = ReplayRecorder(SaveFormat.Current, simulation, interval = 5L)

    recorder.replay(simulation)
    val replay = recorder.replay(simulation)

    replay.checksums.map(_.tick) shouldBe Seq(0L)
    run(replay) shouldBe None
  }

  it should "convert inputs with and without targets" in {
    val actions = Seq(
      TestbedActions.boost(Tick(7L), PlayerId(2), 9L, SpaceId(1), EntityId(index = 4, generation = 1)),
      TestbedActions.setTax(Tick(7L), PlayerId(3), 10L, SpaceId(2), percent = 15)
    )

    actions.foreach { action =>
      val record = ReplayRecords.toRecord(action)
      val restored = ReplayRecords.toAction(Tick(7L), record)

      describe(restored) shouldBe describe(action)
      ReplayRecords.toRecord(restored) shouldBe record
    }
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

  it should "reject recordings whose subsystems change" in {
    val simulation = Simulation.create(TestbedModule(clusters = 1), seed = 3L, Seq(space), SaveScenarios.settings)
    val recorder = ReplayRecorder(SaveFormat.Current, simulation, interval = 1L)

    an[IllegalArgumentException] should be thrownBy recorder.stepped(SaveScenarios.crates())
    an[IllegalArgumentException] should be thrownBy ReplayRecorder(SaveFormat.Current, simulation, interval = 0L)
  }

  it should "continue on the copies loaded by heavy mode" in {
    val simulation = Simulation.create(Hidden(), seed = 1L, Seq(space), SaveScenarios.settings)
    val recorder = ReplayRecorder(SaveFormat.Current, simulation, interval = 5L)
    (0 until 30).foreach { _ =>
      recorder.submitted(Seq.empty, Seq.empty)
      simulation.step()
      recorder.stepped(simulation)
    }
    val replay = recorder.replay(simulation)

    ReplayRunner.run(replay, SaveFormat.Current, () => Hidden(), SaveScenarios.settings) shouldBe None
    ReplayRunner.run(replay, SaveFormat.Current, () => Hidden(), SaveScenarios.settings, heavyInterval = Some(10L)) shouldBe
      Some(Divergence(Tick(15L), Vector("entity-type/hidden.counter")))
  }

  private val space = SaveScenarios.space

  private def recorded(ticks: Int): Replay = {
    val simulation = Simulation.create(TestbedModule(clusters = 1), seed = 3L, Seq(space), SaveScenarios.settings)
    val recorder = ReplayRecorder(SaveFormat.Current, simulation, interval = 5L)
    (0 until ticks).foreach { tick =>
      if (tick == 10)
        Seq(
          Seq(TestbedActions.setTax(Tick(10L), PlayerId(0), 2L, space, percent = 30)),
          Seq(TestbedActions.setTax(Tick(10L), PlayerId(0), 1L, space, percent = 10))
        ).foreach(batch => recorder.submitted(batch, simulation.submit(batch)))
      recorder.submitted(Seq.empty, Seq.empty)
      simulation.step()
      recorder.stepped(simulation)
    }
    recorder.replay(simulation)
  }

  private def run(replay: Replay): Option[Divergence] =
    ReplayRunner.run(replay, SaveFormat.Current, () => TestbedModule(clusters = 1), SaveScenarios.settings)

  private def rejects(replay: Replay): Assertion =
    an[IllegalArgumentException] should be thrownBy run(replay)

  private def describe(action: InputAction): (Tick, PlayerId, Long, SpaceId, String, Option[EntityId], Seq[Byte]) =
    action.payload match {
      case Payload.Module(kind, target, body) =>
        (action.tick, action.player, action.sequence, action.space, kind.name, target, body.toSeq)
    }
}
