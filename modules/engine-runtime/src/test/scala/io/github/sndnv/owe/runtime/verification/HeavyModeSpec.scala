package io.github.sndnv.owe.runtime.verification

import io.github.sndnv.owe.api.core.FactionId
import io.github.sndnv.owe.api.core.Tick
import io.github.sndnv.owe.api.entity.EntityId
import io.github.sndnv.owe.api.entity.WakeRequest
import io.github.sndnv.owe.api.input.PlayerId
import io.github.sndnv.owe.api.map.MapSize
import io.github.sndnv.owe.api.map.Orientation
import io.github.sndnv.owe.api.map.TileCoordinate
import io.github.sndnv.owe.game.testbed.TestbedActions
import io.github.sndnv.owe.game.testbed.TestbedModule
import io.github.sndnv.owe.runtime.save.Crates
import io.github.sndnv.owe.runtime.save.Plots
import io.github.sndnv.owe.runtime.save.Rovers
import io.github.sndnv.owe.runtime.save.SaveFormat
import io.github.sndnv.owe.runtime.save.SaveScenarios
import io.github.sndnv.owe.runtime.save.Trails
import io.github.sndnv.owe.simulation.Simulation
import io.github.sndnv.owe.simulation.map.MapContent
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import scala.collection.immutable.SortedMap
import scala.collection.mutable

class HeavyModeSpec extends AnyFlatSpec with Matchers {
  "Heavy mode" should "continue on loaded copies exactly like a plain run" in {
    val heavy = HeavyMode(
      format = SaveFormat.Current,
      module = () => TestbedModule(clusters = 2),
      settings = SaveScenarios.settings.copy(partitions = 3),
      interval = 7L
    )
    var reloads = 0

    val reference = testbed(identity)
    val checked = testbed { simulation =>
      val next = heavy.check(simulation)
      if (next ne simulation) reloads += 1
      next
    }

    Divergence.find(reference, checked) shouldBe None
    reloads shouldBe 42
  }

  it should "continue simulations with maps on loaded copies exactly like a plain run" in {
    val heavy = HeavyMode(
      format = SaveFormat.Current,
      module = () => Plots(),
      settings = SaveScenarios.settings.copy(partitions = 2),
      interval = 4L
    )
    def run(after: Simulation => Simulation): Vector[Checksums] = {
      var simulation = SaveScenarios.plots(ticks = 0)
      (0 until 40).map { _ =>
        simulation.step()
        simulation = after(simulation)
        Checksums.of(simulation)
      }.toVector
    }

    val checked = run(heavy.check)

    Divergence.find(run(identity), checked) shouldBe None
    checked.last.subsystems.keySet.count(_.startsWith("map/0")) shouldBe 8
  }

  it should "continue simulations with movement layers on loaded copies exactly like a plain run" in {
    val heavy = HeavyMode(
      format = SaveFormat.Current,
      module = () => Trails(),
      settings = SaveScenarios.settings.copy(partitions = 3),
      interval = 3L
    )
    def run(after: Simulation => Simulation): Vector[Checksums] = {
      var simulation = SaveScenarios.trails(ticks = 0)
      (0 until 30).map { _ =>
        simulation.step()
        simulation = after(simulation)
        Checksums.of(simulation)
      }.toVector
    }

    val checked = run(heavy.check)

    Divergence.find(run(identity), checked) shouldBe None
    checked.map(_.subsystems("movement/0")).distinct.size should be > 2
  }

  it should "continue simulations with queued, routed and moving walkers on loaded copies exactly like a plain run" in {
    val heavy = HeavyMode(
      format = SaveFormat.Current,
      module = () => Rovers(),
      settings = SaveScenarios.settings.copy(partitions = 3),
      interval = 3L
    )
    def run(after: Simulation => Simulation): Vector[Checksums] = {
      var simulation = SaveScenarios.rovers(ticks = 0)
      (0 until 30).map { _ =>
        simulation.step()
        simulation = after(simulation)
        Checksums.of(simulation)
      }.toVector
    }

    val checked = run(heavy.check)

    Divergence.find(run(identity), checked) shouldBe None
    checked.map(_.subsystems("movement/0")).distinct.size should be > 10
  }

  it should "compare the derived caches of the original and the loaded copy" in {
    val module = Sheds()
    val simulation = Simulation.create(
      module = module,
      seed = 1L,
      spaces = Seq(SaveScenarios.space),
      settings = SaveScenarios.settings,
      maps = SortedMap(SaveScenarios.space -> MapContent.flat(MapSize(width = 8, height = 8)))
    )
    simulation.place(
      space = SaveScenarios.space,
      entityType = module.Shed,
      origin = TileCoordinate(x = 1, y = 1),
      orientation = Orientation.Rotated0,
      variant = 0,
      faction = FactionId(2),
      wake = WakeRequest.Never
    )(_ => ()): Unit
    simulation.step()

    val checked =
      HeavyMode(format = SaveFormat.Current, module = () => Sheds(), settings = SaveScenarios.settings, interval = 1L)
        .check(simulation)
    val error = the[IllegalStateException] thrownBy HeavyMode(
      format = SaveFormat.Current,
      module = () => Sheds(shedWidth = 2),
      settings = SaveScenarios.settings,
      interval = 1L
    ).check(simulation)

    checked should not be theSameInstanceAs(simulation)
    checked.caches() shouldBe simulation.caches()
    simulation.caches().spaces.flatMap(_.index).size shouldBe 1
    error.getMessage shouldBe "A save round trip changed the derived caches [space/0/occupants] at tick [1]"
  }

  it should "expose state that a module keeps outside of the simulation" in {
    def run(after: Simulation => Simulation): Vector[Checksums] = {
      var simulation =
        Simulation.create(module = Hidden(), seed = 1L, spaces = Seq(SaveScenarios.space), settings = SaveScenarios.settings)
      (0 until 30).map { _ =>
        simulation.step()
        simulation = after(simulation)
        Checksums.of(simulation)
      }.toVector
    }

    val heavy =
      HeavyMode(format = SaveFormat.Current, module = () => Hidden(), settings = SaveScenarios.settings, interval = 10L)

    Divergence.find(run(identity), run(heavy.check)) shouldBe Some(Divergence(Tick(11L), Vector("entity-type/hidden.counter")))
  }

  it should "fail when a save round trip changes the state" in {
    val heavy = HeavyMode(
      format = SaveFormat.Current,
      module = () => Crates.Version2(),
      settings = SaveScenarios.settings,
      interval = 1L
    )

    val error = the[IllegalStateException] thrownBy heavy.check(SaveScenarios.crates())

    error.getMessage shouldBe "A save round trip changed [entity-type/crates.crate, entity-type/crates.pallet] at tick [1]"
  }

  it should "leave simulations alone between checks" in {
    val simulation = SaveScenarios.crates()

    HeavyMode(format = SaveFormat.Current, module = () => Crates.Version2(), settings = SaveScenarios.settings, interval = 2L)
      .check(simulation) should be theSameInstanceAs
      simulation
  }

  it should "reject invalid intervals" in {
    an[IllegalArgumentException] should be thrownBy HeavyMode(
      format = SaveFormat.Current,
      module = () => Crates.Version1(),
      settings = SaveScenarios.settings,
      interval = 0L
    )
  }

  private def testbed(after: Simulation => Simulation): Vector[Checksums] = {
    val module = TestbedModule(clusters = 2)
    val space = SaveScenarios.space
    val player = PlayerId(0)
    var simulation = Simulation.create(module = module, seed = 11L, spaces = Seq(space), settings = SaveScenarios.settings)
    val farms = mutable.ListBuffer.empty[EntityId]
    simulation.inspect(space)(_.foreach(module.types.Farm)(farms += _))
    (0 until 300).map { tick =>
      if (tick == 40)
        simulation.submit(
          Seq(
            TestbedActions.setTax(tick = Tick(40L), player = player, sequence = 1L, space = space, percent = 20),
            TestbedActions.found(tick = Tick(40L), player = player, sequence = 2L, space = space, homes = 5),
            TestbedActions.boost(tick = Tick(40L), player = player, sequence = 3L, space = space, farm = farms.head)
          )
        ): Unit
      simulation.step()
      simulation = after(simulation)
      Checksums.of(simulation)
    }.toVector
  }
}
