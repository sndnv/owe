package io.github.sndnv.owe.runtime.save

import io.github.sndnv.owe.api.core.SpaceId
import io.github.sndnv.owe.api.core.Tick
import io.github.sndnv.owe.api.entity.EntityId
import io.github.sndnv.owe.api.input.PlayerId
import io.github.sndnv.owe.game.testbed.TestbedActions
import io.github.sndnv.owe.game.testbed.TestbedModule
import io.github.sndnv.owe.simulation.Simulation
import io.github.sndnv.owe.simulation.SimulationSettings

import scala.collection.mutable

object SaveScenarios {
  val settings: SimulationSettings = SimulationSettings(partitions = 1, wheelSize = 64, initialCapacity = 64)

  val space: SpaceId = SpaceId(0)

  def crates(): Simulation = {
    val simulation = Simulation.create(Crates.Version1(), seed = 5L, Seq(space), settings)
    simulation.step()
    simulation
  }

  def testbed(module: TestbedModule): Simulation = {
    val simulation = Simulation.create(module, seed = 11L, Seq(space), settings)
    val player = PlayerId(0)
    (0 until 140).foreach { tick =>
      if (tick == 40) {
        val farms = mutable.ListBuffer.empty[EntityId]
        simulation.inspect(space)(_.foreach(module.types.Farm)(farms += _))
        simulation.submit(
          Seq(
            TestbedActions.setTax(Tick(40L), player, 1L, space, percent = 20),
            TestbedActions.found(Tick(40L), player, 2L, space, homes = 5),
            TestbedActions.boost(Tick(40L), player, 3L, space, farms.head)
          )
        ): Unit
      }
      simulation.step()
    }
    simulation
  }
}
