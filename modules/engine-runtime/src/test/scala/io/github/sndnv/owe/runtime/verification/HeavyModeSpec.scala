package io.github.sndnv.owe.runtime.verification

import io.github.sndnv.owe.api.core.Tick
import io.github.sndnv.owe.api.entity.EntityId
import io.github.sndnv.owe.api.input.PlayerId
import io.github.sndnv.owe.game.testbed.TestbedActions
import io.github.sndnv.owe.game.testbed.TestbedModule
import io.github.sndnv.owe.runtime.save.Crates
import io.github.sndnv.owe.runtime.save.SaveFormat
import io.github.sndnv.owe.runtime.save.SaveScenarios
import io.github.sndnv.owe.simulation.Simulation
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import scala.collection.mutable

class HeavyModeSpec extends AnyFlatSpec with Matchers {
  "Heavy mode" should "continue on loaded copies exactly like a plain run" in {
    val heavy = HeavyMode(
      SaveFormat.Current,
      () => TestbedModule(clusters = 2),
      SaveScenarios.settings.copy(partitions = 3),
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

  it should "expose state that a module keeps outside of the simulation" in {
    def run(after: Simulation => Simulation): Vector[Checksums] = {
      var simulation = Simulation.create(Hidden(), seed = 1L, Seq(SaveScenarios.space), SaveScenarios.settings)
      (0 until 30).map { _ =>
        simulation.step()
        simulation = after(simulation)
        Checksums.of(simulation)
      }.toVector
    }

    val heavy = HeavyMode(SaveFormat.Current, () => Hidden(), SaveScenarios.settings, interval = 10L)

    Divergence.find(run(identity), run(heavy.check)) shouldBe Some(Divergence(Tick(11L), Vector("entity-type/hidden.counter")))
  }

  it should "fail when a save round trip changes the state" in {
    val heavy = HeavyMode(SaveFormat.Current, () => Crates.Version2(), SaveScenarios.settings, interval = 1L)

    val error = the[IllegalStateException] thrownBy heavy.check(SaveScenarios.crates())

    error.getMessage shouldBe "A save round trip changed [entity-type/crates.crate, entity-type/crates.pallet] at tick [1]"
  }

  it should "leave simulations alone between checks" in {
    val simulation = SaveScenarios.crates()

    HeavyMode(SaveFormat.Current, () => Crates.Version2(), SaveScenarios.settings, interval = 2L)
      .check(simulation) should be theSameInstanceAs
      simulation
  }

  it should "reject invalid intervals" in {
    an[IllegalArgumentException] should be thrownBy HeavyMode(
      SaveFormat.Current,
      () => Crates.Version1(),
      SaveScenarios.settings,
      interval = 0L
    )
  }

  private def testbed(after: Simulation => Simulation): Vector[Checksums] = {
    val module = TestbedModule(clusters = 2)
    val space = SaveScenarios.space
    val player = PlayerId(0)
    var simulation = Simulation.create(module, seed = 11L, Seq(space), SaveScenarios.settings)
    val farms = mutable.ListBuffer.empty[EntityId]
    simulation.inspect(space)(_.foreach(module.types.Farm)(farms += _))
    (0 until 300).map { tick =>
      if (tick == 40)
        simulation.submit(
          Seq(
            TestbedActions.setTax(Tick(40L), player, 1L, space, percent = 20),
            TestbedActions.found(Tick(40L), player, 2L, space, homes = 5),
            TestbedActions.boost(Tick(40L), player, 3L, space, farms.head)
          )
        ): Unit
      simulation.step()
      simulation = after(simulation)
      Checksums.of(simulation)
    }.toVector
  }
}
