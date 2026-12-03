package io.github.sndnv.owe.runtime.verification

import io.github.sndnv.owe.api.core.Tick
import io.github.sndnv.owe.game.testbed.TestbedModule
import io.github.sndnv.owe.runtime.save.SaveFormat
import io.github.sndnv.owe.runtime.save.SaveScenarios
import io.github.sndnv.owe.simulation.Simulation
import io.github.sndnv.owe.simulation.SimulationSettings
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import scala.collection.immutable.SortedMap

class ChecksumsSpec extends AnyFlatSpec with Matchers {
  "Checksums" should "cover the seed, the allocator, every space and every entity type" in {
    Checksums.of(SaveScenarios.crates()) shouldBe Checksums(
      tick = Tick(1L),
      subsystems = SortedMap(
        "allocator" -> 2450860997L,
        "entity-type/crates.crate" -> 696426901L,
        "seed" -> 998745546L,
        "space/0" -> 717859079L
      )
    )
  }

  they should "cover the seed" in {
    def checksums(seed: Long): Checksums =
      Checksums.of(Simulation.create(Hidden(), seed, Seq(SaveScenarios.space), SaveScenarios.settings))

    Divergence.between(checksums(seed = 1L), checksums(seed = 2L)) shouldBe Some(Divergence(Tick(0L), Vector("seed")))
  }

  they should "be equal for identical runs" in {
    Checksums.of(SaveScenarios.testbed(TestbedModule(clusters = 2))) shouldBe
      Checksums.of(SaveScenarios.testbed(TestbedModule(clusters = 2)))
  }

  they should "be equal for loaded copies that use other settings" in {
    val module = TestbedModule(clusters = 2)
    val original = SaveScenarios.testbed(module)

    val loaded = SaveFormat.Current.read(
      SaveFormat.Current.write(original),
      module,
      SimulationSettings(partitions = 3, wheelSize = 4, initialCapacity = 1)
    )

    Checksums.of(loaded.simulation) shouldBe Checksums.of(original)
  }
}
