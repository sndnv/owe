package io.github.sndnv.owe.runtime.save

import io.github.sndnv.owe.api.core.SpaceId
import io.github.sndnv.owe.api.core.Tick
import io.github.sndnv.owe.api.entity.EntityId
import io.github.sndnv.owe.api.input.PlayerId
import io.github.sndnv.owe.game.testbed.TestbedActions
import io.github.sndnv.owe.game.testbed.TestbedModule
import io.github.sndnv.owe.simulation.Simulation
import io.github.sndnv.owe.simulation.SimulationSettings
import io.github.sndnv.owe.simulation.map.MapContent

import scala.collection.immutable.SortedMap
import scala.collection.mutable

object SaveScenarios {
  val settings: SimulationSettings = SimulationSettings(partitions = 1, wheelSize = 64, initialCapacity = 64)

  val space: SpaceId = SpaceId(0)

  def crates(): Simulation = {
    val simulation = Simulation.create(module = Crates.Version1(), seed = 5L, spaces = Seq(space), settings = settings)
    simulation.step()
    simulation
  }

  def plots(ticks: Int = 10): Simulation = {
    val simulation = Simulation.create(
      module = Plots(),
      seed = 3L,
      spaces = Seq(space, SpaceId(1)),
      settings = settings,
      maps = SortedMap(space -> MapContent.flat(Plots.Size))
    )
    (0 until ticks).foreach(_ => simulation.step())
    simulation
  }

  def trails(ticks: Int = 12): Simulation = {
    val simulation = Simulation.create(
      module = Trails(),
      seed = 7L,
      spaces = Seq(space, SpaceId(1)),
      settings = settings,
      maps = SortedMap(space -> Trails.Terrain)
    )
    (0 until ticks).foreach(_ => simulation.step())
    simulation
  }

  def rovers(ticks: Int = 14): Simulation = {
    val simulation = Simulation.create(
      module = Rovers(),
      seed = 9L,
      spaces = Seq(space, SpaceId(1)),
      settings = settings,
      maps = SortedMap(space -> Rovers.Terrain)
    )
    (0 until ticks).foreach(_ => simulation.step())
    simulation
  }

  def testbed(module: TestbedModule): Simulation = {
    val simulation = Simulation.create(module = module, seed = 11L, spaces = Seq(space), settings = settings)
    val player = PlayerId(0)
    (0 until 140).foreach { tick =>
      if (tick == 40) {
        val farms = mutable.ListBuffer.empty[EntityId]
        simulation.inspect(space)(_.foreach(module.types.Farm)(farms += _))
        simulation.submit(
          Seq(
            TestbedActions.setTax(tick = Tick(40L), player = player, sequence = 1L, space = space, percent = 20),
            TestbedActions.found(tick = Tick(40L), player = player, sequence = 2L, space = space, homes = 5),
            TestbedActions.boost(tick = Tick(40L), player = player, sequence = 3L, space = space, farm = farms.head)
          )
        ): Unit
      }
      simulation.step()
    }
    simulation
  }
}
