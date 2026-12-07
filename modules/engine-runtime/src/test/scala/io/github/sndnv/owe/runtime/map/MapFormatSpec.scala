package io.github.sndnv.owe.runtime.map

import com.google.protobuf.InvalidProtocolBufferException
import io.github.sndnv.owe.api.core.Fixed
import io.github.sndnv.owe.api.core.SpaceId
import io.github.sndnv.owe.api.core.Tick
import io.github.sndnv.owe.api.entity.EntityId
import io.github.sndnv.owe.api.map.MapSize
import io.github.sndnv.owe.api.module.migration.ColumnState
import io.github.sndnv.owe.protocol.map.MapFile
import io.github.sndnv.owe.protocol.map.MapHeader
import io.github.sndnv.owe.protocol.map.StructureRecord
import io.github.sndnv.owe.protocol.save.ColumnKind
import io.github.sndnv.owe.runtime.save.Plots
import io.github.sndnv.owe.runtime.save.SaveScenarios
import io.github.sndnv.owe.runtime.verification.Sheds
import io.github.sndnv.owe.simulation.Simulation
import io.github.sndnv.owe.simulation.SimulationState
import io.github.sndnv.owe.simulation.map.MapContent
import org.scalactic.source.Position
import org.scalatest.Assertion
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import scala.collection.immutable.SortedMap
import scala.util.Using

class MapFormatSpec extends AnyFlatSpec with Matchers {
  "A MapFormat" should "write maps that read back unchanged" in {
    val maps = SortedMap(SpaceId(0) -> Plots.Terrain, SpaceId(2) -> MapContent.generate(MapSize(width = 2, height = 3))(_.y))

    MapFormat.read(MapFormat.write(module, maps), module) shouldBe maps
  }

  it should "read the stored maps and write them back unchanged" in {
    val plots = fixture("plots-v2.map")
    val sheds = fixture("sheds-v2.map")

    MapFormat.read(plots, module) shouldBe SortedMap(SpaceId(0) -> Plots.Terrain)
    MapFormat.write(module, MapFormat.read(plots, module)) shouldBe plots
    MapFile.parseFrom(plots).getHeader shouldBe MapHeader(format = 2, module = "plots")
    MapFormat.read(sheds, Sheds().id) shouldBe SortedMap(SpaceId(0) -> Sheds.Yard)
    MapFormat.write(Sheds().id, MapFormat.read(sheds, Sheds().id)) shouldBe sheds
  }

  it should "read stored maps of the previous format" in {
    MapFile.parseFrom(fixture("plots-v1.map")).getHeader.format shouldBe 1
    MapFormat.write(module, MapFormat.read(fixture("plots-v1.map"), module)) shouldBe fixture("plots-v2.map")
  }

  it should "create simulations with the structures of stored maps" in {
    val module = Sheds()
    val simulation = Simulation.create(
      module = module,
      seed = 3L,
      spaces = Seq(SpaceId(0)),
      settings = SaveScenarios.settings,
      maps = MapFormat.read(fixture("sheds-v2.map"), module.id)
    )

    simulation
      .inspect(SpaceId(0)) { view =>
        Sheds.Yard.structures.map(structure => view.placementOf(view.occupant(structure.origin)))
      }
      .map(placed => (placed.origin, placed.orientation, placed.faction)) shouldBe
      Sheds.Yard.structures.map(structure => (structure.origin, structure.orientation, structure.faction))
  }

  it should "create simulations from stored maps" in {
    val tiles = Plots.Size.width * Plots.Size.height

    val simulation = Simulation.create(
      module = Plots(),
      seed = 3L,
      spaces = Seq(SpaceId(0), SpaceId(1)),
      settings = SaveScenarios.settings,
      maps = MapFormat.read(fixture("plots-v2.map"), module)
    )

    Plots.Terrain.heights(19) shouldBe 2
    simulation.snapshot().spaces.map(_.map) shouldBe Vector(
      Some(
        SimulationState.SpaceMap(
          size = Plots.Size,
          heights = Plots.Terrain.heights.updated(341, -1),
          layers = Vector(
            ColumnState.IntValues("plots.fertility", Vector.tabulate(tiles)(tile => tile % 20 % 3).updated(37, 5)),
            ColumnState.FixedValues("plots.growth", Vector.fill(tiles)(Fixed.fromInt(0))),
            ColumnState.LongValues("plots.harvested", Vector.fill(tiles)(0L)),
            ColumnState.TickValues("plots.tended", Vector.fill(tiles)(Tick(0L))),
            ColumnState.EntityIdValues("plots.keeper", Vector.fill(tiles)(EntityId.Empty)),
            ColumnState.BooleanValues("plots.fallow", Vector.tabulate(tiles)(_ < 20).updated(359, true))
          ),
          versions = Vector(0L, 1L, 1L, 1L)
        )
      ),
      None
    )
  }

  it should "reject maps it cannot read" in {
    rejects(edited(_.copy(header = None)))
    rejects(edited(file => file.copy(header = file.header.map(_.copy(format = 0)))))
    rejects(edited(file => file.copy(header = file.header.map(_.copy(format = 3)))))
    rejects(edited(file => file.copy(header = file.header.map(_.copy(module = "other")))))
    rejects(edited(file => file.copy(spaces = file.spaces ++ file.spaces)))
    rejects(edited(file => file.copy(spaces = file.spaces.map(_.copy(space = 2)) ++ file.spaces)))
    rejects(edited(file => file.copy(spaces = file.spaces.map(_.copy(space = -1)))))
    rejects(edited(file => file.copy(spaces = file.spaces.map(_.copy(width = 0)))))
    rejects(edited { file =>
      file.copy(spaces =
        file.spaces.map(space => space.copy(layers = space.layers.map(_.copy(kind = ColumnKind.COLUMN_KIND_UNSPECIFIED))))
      )
    })
    a[InvalidProtocolBufferException] should be thrownBy MapFormat.read(Array[Byte](-1), module)

    val sheds = MapFile.parseFrom(fixture("sheds-v2.map"))
    def rejectsStructures(edit: StructureRecord => StructureRecord)(using Position): Assertion =
      an[IllegalArgumentException] should be thrownBy MapFormat.read(
        sheds.copy(spaces = sheds.spaces.map(space => space.copy(structures = space.structures.map(edit)))).toByteArray,
        Sheds().id
      )
    rejectsStructures(_.copy(orientation = 8))
    rejectsStructures(_.copy(orientation = -1))
    rejectsStructures(_.copy(x = -1))
    rejectsStructures(_.copy(faction = -1))
  }

  it should "leave the checks against the module's layers to simulation creation" in {
    val maps = MapFormat.read(edited(file => file.copy(spaces = file.spaces.map(space => space.copy(heights = Seq(1))))), module)

    an[IllegalArgumentException] should be thrownBy Simulation.create(
      module = Plots(),
      seed = 3L,
      spaces = Seq(SpaceId(0)),
      settings = SaveScenarios.settings,
      maps = maps
    )
  }

  private val module = Plots().id

  private def fixture(name: String): Array[Byte] =
    Using.resource(getClass.getResourceAsStream(s"/maps/$name"))(_.readAllBytes())

  private def edited(edit: MapFile => MapFile): Array[Byte] =
    edit(MapFile.parseFrom(fixture("plots-v2.map"))).toByteArray

  private def rejects(bytes: Array[Byte])(using Position): Assertion =
    an[IllegalArgumentException] should be thrownBy MapFormat.read(bytes, module)
}
