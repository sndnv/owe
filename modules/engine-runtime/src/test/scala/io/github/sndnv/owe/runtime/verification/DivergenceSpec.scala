package io.github.sndnv.owe.runtime.verification

import io.github.sndnv.owe.api.core.Tick
import io.github.sndnv.owe.api.module.GameModule
import io.github.sndnv.owe.game.testbed.TestbedModule
import io.github.sndnv.owe.runtime.save.SaveScenarios
import io.github.sndnv.owe.simulation.Simulation
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import scala.collection.immutable.SortedMap

class DivergenceSpec extends AnyFlatSpec with Matchers {
  "A Divergence" should "be reported with the first tick and subsystem that an injected change affects" in {
    def run(module: GameModule): Vector[Checksums] = {
      val simulation =
        Simulation.create(module = module, seed = 11L, spaces = Seq(SaveScenarios.space), settings = SaveScenarios.settings)
      (0 until 100).map { _ =>
        simulation.step()
        Checksums.of(simulation)
      }.toVector
    }

    val reference = run(TestbedModule(clusters = 1))
    val perturbed = run(Perturbed(TestbedModule(clusters = 1), at = Tick(57L)))

    Divergence.find(reference, perturbed) shouldBe Some(Divergence(Tick(58L), Vector("entity-type/testbed.city")))
    Divergence.find(reference, reference) shouldBe None
  }

  it should "report subsystems that only one side has" in {
    val expected = Checksums(Tick(3L), SortedMap("allocator" -> 1L, "space/0" -> 2L, "space/1" -> 3L))
    val actual = Checksums(Tick(3L), SortedMap("allocator" -> 1L, "space/0" -> 4L, "space/2" -> 3L))

    Divergence.between(expected, actual) shouldBe Some(Divergence(Tick(3L), Vector("space/0", "space/1", "space/2")))
    Divergence.between(expected, expected) shouldBe None
  }

  it should "reject checksums for different ticks" in {
    val first = Checksums(Tick(1L), SortedMap("allocator" -> 1L))
    val second = Checksums(Tick(2L), SortedMap("allocator" -> 1L))

    an[IllegalArgumentException] should be thrownBy Divergence.between(first, second)
    an[IllegalArgumentException] should be thrownBy Divergence.find(Seq(first), Seq(second))
    an[IllegalArgumentException] should be thrownBy Divergence.find(Seq(first, second), Seq(first))
  }
}
