package io.github.sndnv.owe.runtime.replay

import io.github.sndnv.owe.api.core.SpaceId
import io.github.sndnv.owe.api.core.Tick
import io.github.sndnv.owe.api.entity.EntityId
import io.github.sndnv.owe.api.entity.EntityType
import io.github.sndnv.owe.api.input.InputAction
import io.github.sndnv.owe.api.input.PlayerId
import io.github.sndnv.owe.game.testbed.TestbedActions
import io.github.sndnv.owe.game.testbed.TestbedModule
import io.github.sndnv.owe.protocol.replay.Replay
import io.github.sndnv.owe.runtime.save.SaveFormat
import io.github.sndnv.owe.simulation.Simulation
import io.github.sndnv.owe.simulation.SimulationSettings

import scala.collection.mutable
import scala.util.Using

object Goldens {
  final case class Golden(name: String, seed: Long, clusters: Int, spaces: Seq[SpaceId], ticks: Int) {
    def module(): TestbedModule = TestbedModule(clusters)
  }

  val all: Seq[Golden] = Seq(
    Golden(name = "testbed-one-space", seed = 11L, clusters = 3, spaces = Seq(SpaceId(0)), ticks = 600),
    Golden(name = "testbed-two-spaces", seed = 23L, clusters = 2, spaces = Seq(SpaceId(0), SpaceId(1)), ticks = 400)
  )

  val settings: SimulationSettings = SimulationSettings(partitions = 1, wheelSize = 64, initialCapacity = 64)

  def load(golden: Golden): Replay =
    Using.resource(getClass.getResourceAsStream(s"/replays/${golden.name}.replay"))(Replay.parseFrom)

  def record(golden: Golden): Replay = {
    val module = golden.module()
    val simulation = Simulation.create(module, golden.seed, golden.spaces, settings)
    val recorder = ReplayRecorder(SaveFormat.Current, simulation, interval = 1L)
    (0 until golden.ticks).foreach { tick =>
      val inputs = golden.spaces.flatMap(space => script(module, simulation, space, tick))
      if (inputs.nonEmpty) recorder.submitted(inputs, simulation.submit(inputs))
      simulation.step()
      recorder.stepped(simulation)
    }
    recorder.replay(simulation)
  }

  private def script(module: TestbedModule, simulation: Simulation, space: SpaceId, tick: Int): Seq[InputAction] = {
    val at = Tick(tick.toLong)
    val player = PlayerId(space.value)
    val sequence = tick.toLong
    tick match {
      case 40  => Seq(TestbedActions.setTax(at, player, sequence, space, percent = 20))
      case 75  => Seq(TestbedActions.found(at, player, sequence, space, homes = 5))
      case 120 => Seq(TestbedActions.boost(at, player, sequence, space, first(simulation, space, module.types.Farm)))
      case 150 => Seq(TestbedActions.setTax(at, player, sequence, space, percent = 80))
      case 200 => Seq(TestbedActions.boost(at, player, sequence, space, first(simulation, space, module.types.Home)))
      case 260 => Seq(TestbedActions.found(at, player, sequence, space, homes = 3))
      case 300 => Seq(TestbedActions.setTax(at, player, sequence, space, percent = 5))
      case 350 => Seq(TestbedActions.boost(at, player, sequence, space, first(simulation, space, module.types.Farm)))
      case _   => Seq.empty
    }
  }

  private def first(simulation: Simulation, space: SpaceId, entityType: EntityType): EntityId = {
    val found = mutable.ListBuffer.empty[EntityId]
    simulation.inspect(space)(_.foreach(entityType)(found += _))
    found.head
  }
}
