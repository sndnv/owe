package io.github.sndnv.owe.runtime.verification

import io.github.sndnv.owe.api.core.Tick
import io.github.sndnv.owe.api.input.CoreAction
import io.github.sndnv.owe.api.input.InputAction
import io.github.sndnv.owe.api.input.Payload
import io.github.sndnv.owe.api.input.PlayerId
import io.github.sndnv.owe.api.map.TileCoordinate
import io.github.sndnv.owe.api.module.migration.ColumnState
import io.github.sndnv.owe.game.testbed.TestbedModule
import io.github.sndnv.owe.runtime.save.Plots
import io.github.sndnv.owe.runtime.save.SaveFormat
import io.github.sndnv.owe.runtime.save.SaveScenarios
import io.github.sndnv.owe.simulation.Simulation
import io.github.sndnv.owe.simulation.SimulationSettings
import io.github.sndnv.owe.simulation.SimulationState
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

  they should "cover every map, its height and each of its layers" in {
    Checksums.of(SaveScenarios.plots()).subsystems.keySet.toVector shouldBe Vector(
      "allocator",
      "entity-type/plots.farmer",
      "map/0",
      "map/0/owe.height",
      "map/0/plots.fallow",
      "map/0/plots.fertility",
      "map/0/plots.growth",
      "map/0/plots.harvested",
      "map/0/plots.keeper",
      "map/0/plots.tended",
      "seed",
      "space/0",
      "space/1",
      "undo/0"
    )
  }

  they should "attribute undo records to their own subsystem" in {
    val module = Sheds()
    val original = Simulation.create(
      module = module,
      seed = 1L,
      spaces = Seq(SaveScenarios.space),
      settings = SaveScenarios.settings,
      maps = SortedMap(SaveScenarios.space -> Sheds.Yard)
    )
    val action = CoreAction.Place(entityType = "sheds.shed", origin = TileCoordinate(x = 6, y = 6), orientation = None)
    original.submit(
      Seq(
        InputAction(
          tick = Tick(0L),
          player = PlayerId(1),
          sequence = 1L,
          space = SaveScenarios.space,
          payload = Payload.Core(action)
        )
      )
    ): Unit
    original.step()
    val state = original.snapshot()
    def changed(edit: SimulationState.UndoRecord => SimulationState.UndoRecord): Option[Divergence] = {
      val edited = state.copy(spaces = state.spaces.map(space => space.copy(undo = space.undo.map(edit))))
      Divergence.between(
        Checksums.of(original),
        Checksums.of(Simulation.restore(module = Sheds(), state = edited, settings = SaveScenarios.settings))
      )
    }

    state.spaces.map(_.undo.size) shouldBe Vector(1)
    changed(_.copy(price = 3L)) shouldBe Some(Divergence(Tick(1L), Vector(s"undo/${SaveScenarios.space.value}")))
    changed(identity) shouldBe None
  }

  they should "attribute map changes to the changed part of the map" in {
    val original = SaveScenarios.plots()
    val state = original.snapshot()
    def changed(edit: SimulationState.SpaceMap => SimulationState.SpaceMap): Option[Divergence] = {
      val edited = state.copy(spaces = state.spaces.map(space => space.copy(map = space.map.map(edit))))
      Divergence.between(
        Checksums.of(original),
        Checksums.of(Simulation.restore(module = Plots(), state = edited, settings = SaveScenarios.settings))
      )
    }

    changed(map => map.copy(heights = map.heights.updated(5, 9))) shouldBe Some(Divergence(Tick(10L), Vector("map/0/owe.height")))
    changed(map => map.copy(layers = map.layers.updated(0, ColumnState.IntValues("plots.fertility", map.heights)))) shouldBe
      Some(Divergence(Tick(10L), Vector("map/0/plots.fertility")))
    changed(map => map.copy(versions = map.versions.updated(3, 7L))) shouldBe Some(Divergence(Tick(10L), Vector("map/0")))
    changed(identity) shouldBe None
  }

  they should "cover the seed" in {
    def checksums(seed: Long): Checksums =
      Checksums.of(
        Simulation.create(module = Hidden(), seed = seed, spaces = Seq(SaveScenarios.space), settings = SaveScenarios.settings)
      )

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
      bytes = SaveFormat.Current.write(original),
      module = module,
      settings = SimulationSettings(partitions = 3, wheelSize = 4, initialCapacity = 1)
    )

    Checksums.of(loaded.simulation) shouldBe Checksums.of(original)
  }
}
