package io.github.sndnv.owe.runtime.save

import com.google.protobuf.ByteString
import com.google.protobuf.InvalidProtocolBufferException
import io.github.sndnv.owe.api.core.Tick
import io.github.sndnv.owe.api.entity.EntityId
import io.github.sndnv.owe.api.input.CoreAction
import io.github.sndnv.owe.api.input.InputAction
import io.github.sndnv.owe.api.input.Payload
import io.github.sndnv.owe.api.input.PlayerId
import io.github.sndnv.owe.api.map.TileCoordinate
import io.github.sndnv.owe.api.map.TileRectangle
import io.github.sndnv.owe.api.module.GameModule
import io.github.sndnv.owe.api.module.migration.ColumnState
import io.github.sndnv.owe.api.module.migration.EntityTypeState
import io.github.sndnv.owe.api.module.migration.ModuleMigration
import io.github.sndnv.owe.game.testbed.TestbedFactory
import io.github.sndnv.owe.game.testbed.TestbedModule
import io.github.sndnv.owe.protocol.save.ColumnKind
import io.github.sndnv.owe.protocol.save.MapSection
import io.github.sndnv.owe.protocol.save.Save
import io.github.sndnv.owe.protocol.save.SaveHeader
import io.github.sndnv.owe.runtime.config.ConfigHash
import io.github.sndnv.owe.runtime.config.ModuleLoader
import io.github.sndnv.owe.runtime.verification.Sheds
import io.github.sndnv.owe.simulation.Simulation
import io.github.sndnv.owe.simulation.SimulationSettings
import org.scalatest.Assertion
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import scala.collection.immutable.SortedMap
import scala.collection.mutable
import scala.util.Using

class SaveFormatSpec extends AnyFlatSpec with Matchers {
  import SaveFormatSpec.EngineStep
  import SaveFormatSpec.ModuleStep

  "A SaveFormat" should "write the engine's and the module's versions into the header" in {
    Save.parseFrom(SaveFormat.Current.write(SaveScenarios.crates())).getHeader shouldBe SaveHeader(
      engineSchema = 2,
      engineBehavior = 1,
      module = "crates",
      moduleSchema = 1,
      moduleBehavior = 1,
      configHash = ConfigHash.Empty,
      episode = "",
      seed = 5L
    )
  }

  it should "record the config of loaded modules and flag saves written under another config" in {
    val loaded = ModuleLoader.load(TestbedFactory, overrides = Seq("testbed.parameters.homes-per-cluster = 6"))
    val format = SaveFormat.Current.withConfigHash(loaded.configHash)
    val simulation =
      Simulation.create(module = loaded.module, seed = 11L, spaces = Seq(SaveScenarios.space), settings = settings)
    (0 until 20).foreach(_ => simulation.step())

    val bytes = format.write(simulation)

    Save.parseFrom(bytes).getHeader.configHash shouldBe loaded.configHash
    format.read(bytes = bytes, module = loaded.module, settings = settings).behaviorChanged shouldBe false
    SaveFormat.Current.read(bytes = bytes, module = loaded.module, settings = settings).behaviorChanged shouldBe true
    format
      .withConfigHash(ModuleLoader.load(TestbedFactory, overrides = Seq.empty).configHash)
      .read(bytes = bytes, module = loaded.module, settings = settings)
      .behaviorChanged shouldBe true
  }

  it should "load saves that continue exactly like the original simulation" in {
    val module = TestbedModule(clusters = 2)
    val original = SaveScenarios.testbed(module)
    original.snapshot().allocator.free should not be sorted

    val loaded = SaveFormat.Current.read(
      bytes = SaveFormat.Current.write(original),
      module = module,
      settings = SimulationSettings(partitions = 3, wheelSize = 16, initialCapacity = 8)
    )

    loaded.simulation.snapshot() shouldBe original.snapshot()
    loaded.behaviorChanged shouldBe false

    (0 until 200).foreach { _ =>
      original.step()
      loaded.simulation.step()
    }

    SaveFormat.Current.write(loaded.simulation) shouldBe SaveFormat.Current.write(original)
  }

  it should "read stored saves and write them back unchanged" in {
    val testbed = fixture("testbed-v2.save")
    val plots = fixture("plots-v2.save")

    SaveFormat.Current.write(
      SaveFormat.Current.read(bytes = testbed, module = TestbedModule(clusters = 2), settings = settings).simulation
    ) shouldBe testbed
    SaveFormat.Current.write(SaveFormat.Current.read(bytes = plots, module = Plots(), settings = settings).simulation) shouldBe
      plots
  }

  it should "migrate stored saves of the previous engine schema" in {
    val loaded =
      SaveFormat.Current.read(bytes = fixture("testbed-v1.save"), module = TestbedModule(clusters = 2), settings = settings)

    loaded.header.engineSchema shouldBe 1
    loaded.behaviorChanged shouldBe false
    SaveFormat.Current.write(loaded.simulation) shouldBe fixture("testbed-v2.save")
  }

  it should "load saves with maps that continue exactly like the original simulation" in {
    val original = SaveScenarios.plots()
    original.snapshot().spaces.map(_.map.isDefined) shouldBe Vector(true, false)

    val loaded = SaveFormat.Current.read(
      bytes = SaveFormat.Current.write(original),
      module = Plots(),
      settings = SimulationSettings(partitions = 2, wheelSize = 4, initialCapacity = 1)
    )

    loaded.simulation.snapshot() shouldBe original.snapshot()

    (0 until 30).foreach { _ =>
      original.step()
      loaded.simulation.step()
    }

    SaveFormat.Current.write(loaded.simulation) shouldBe SaveFormat.Current.write(original)
  }

  it should "load saves with undo records that continue exactly like the original simulation" in {
    val original = sheds()
    val loaded = SaveFormat.Current.read(bytes = SaveFormat.Current.write(original), module = Sheds(), settings = settings)
    val undo = Seq(
      InputAction(
        tick = Tick(1L),
        player = PlayerId(1),
        sequence = 1L,
        space = SaveScenarios.space,
        payload = Payload.Core(CoreAction.Undo(2L))
      )
    )

    loaded.simulation.snapshot() shouldBe original.snapshot()
    original.snapshot().spaces.map(_.undo.size) shouldBe Vector(2)
    loaded.simulation.submit(undo) shouldBe original.submit(undo)
    original.step()
    loaded.simulation.step()

    SaveFormat.Current.write(loaded.simulation) shouldBe SaveFormat.Current.write(original)
    original.snapshot().spaces.map(_.undo.size) shouldBe Vector(1)
  }

  it should "drop undo records when the module's schema changes" in {
    val bytes = SaveFormat.Current.write(sheds())

    SaveFormat.Current
      .read(bytes = bytes, module = Sheds(schema = 2), settings = settings)
      .simulation
      .snapshot()
      .spaces
      .map(_.undo) shouldBe
      Vector(Vector.empty)
    SaveFormat.Current
      .read(bytes = bytes, module = Sheds(), settings = settings)
      .simulation
      .snapshot()
      .spaces
      .map(_.undo.size) shouldBe Vector(2)
  }

  it should "reject saves with invalid maps" in {
    def withMap(edit: MapSection => MapSection): Array[Byte] = {
      val save = Save.parseFrom(fixture("plots-v2.save"))
      save.copy(spaces = save.spaces.map(space => space.copy(map = space.map.map(edit)))).toByteArray
    }

    rejects(withMap(_.copy(width = 0)), module = Plots())
    rejects(withMap(map => map.copy(heights = map.heights.drop(1))), module = Plots())
    rejects(
      withMap(map => map.copy(layers = map.layers.map(_.copy(kind = ColumnKind.COLUMN_KIND_UNSPECIFIED)))),
      module = Plots()
    )
    rejects(withMap(map => map.copy(versions = map.versions.drop(1))), module = Plots())
  }

  it should "migrate stored saves through the module's migrations" in {
    val loaded = SaveFormat.Current.read(bytes = fixture("crates-v1.save"), module = Crates.Version2(), settings = settings)
    val crates =
      Vector(EntityId(index = 0, generation = 0), EntityId(index = 1, generation = 0), EntityId(index = 2, generation = 0))

    loaded.header.moduleSchema shouldBe 1
    loaded.behaviorChanged shouldBe false
    loaded.simulation.snapshot().entityTypes shouldBe Vector(
      EntityTypeState(
        name = "crates.crate",
        entities = crates,
        columns = Vector(
          ColumnState.LongValues("amount", Vector(0L, 4L, 7L)),
          ColumnState.EntityIdValues("owner", Vector(EntityId.Empty, crates(0), crates(0))),
          ColumnState.BooleanValues("closed", Vector(false, true, true))
        )
      ),
      EntityTypeState(
        name = "crates.pallet",
        entities = Vector.empty,
        columns = Vector(ColumnState.IntValues("load", Vector.empty))
      )
    )
    Save.parseFrom(SaveFormat.Current.write(loaded.simulation)).getHeader.moduleSchema shouldBe 2
  }

  it should "apply engine migrations in order" in {
    val applied = mutable.ListBuffer.empty[Int]
    def step(from: Int, change: Long => Long): EngineMigration =
      EngineStep(
        from,
        save => {
          applied += from
          save.copy(header = save.header.map(header => header.copy(seed = change(header.seed))))
        }
      )
    val format = SaveFormat(schemaVersion = 3, migrations = Seq(step(from = 2, _ * 10L), step(from = 1, _ + 1L)))

    val loaded = format.read(bytes = fixture("crates-v1.save"), module = Crates.Version1(), settings = settings)

    applied.toList shouldBe List(1, 2)
    loaded.simulation.snapshot().seed shouldBe 60L
    loaded.header.engineSchema shouldBe 1
  }

  it should "flag saves written under older behavior or another configuration" in {
    val stored = fixture("crates-v1.save")

    SaveFormat.Current
      .read(bytes = withHeader(_.copy(engineBehavior = 0)), module = Crates.Version2(), settings = settings)
      .behaviorChanged shouldBe true
    SaveFormat.Current
      .read(bytes = stored, module = Crates.Version2(behavior = 2), settings = settings)
      .behaviorChanged shouldBe true
    SaveFormat.Current
      .read(
        bytes = withHeader(_.copy(configHash = ByteString.copyFromUtf8("other"))),
        module = Crates.Version2(),
        settings = settings
      )
      .behaviorChanged shouldBe true
    SaveFormat.Current.read(bytes = stored, module = Crates.Version2(), settings = settings).behaviorChanged shouldBe false
  }

  it should "reject saves it cannot read" in {
    val stored = fixture("crates-v1.save")

    rejects(edited(_.copy(header = None)))
    rejects(withHeader(_.copy(engineSchema = 3)))
    rejects(withHeader(_.copy(engineSchema = 0)))
    rejects(withHeader(_.copy(engineBehavior = 2)))
    rejects(withHeader(_.copy(module = "other")))
    rejects(withHeader(_.copy(moduleSchema = 2)), module = Crates.Version1())
    rejects(withHeader(_.copy(moduleSchema = 0)))
    rejects(withHeader(_.copy(moduleBehavior = 2)))
    rejects(stored, format = SaveFormat(schemaVersion = 2, migrations = Seq.empty))
    rejects(stored, module = Crates.Version2(schema = 3, steps = Seq(ModuleStep(from = 2))))
    rejects(edited { save =>
      save.copy(entityTypes = save.entityTypes.map { entityType =>
        entityType.copy(columns = entityType.columns.map(_.copy(kind = ColumnKind.COLUMN_KIND_UNSPECIFIED)))
      })
    })
    rejects(edited(save => save.copy(spaces = save.spaces.map(_.copy(wakeTicks = Seq(1L))))))
    a[InvalidProtocolBufferException] should be thrownBy SaveFormat.Current.read(
      bytes = Array[Byte](-1),
      module = Crates.Version2(),
      settings = settings
    )
  }

  it should "reject invalid engine migrations" in {
    an[IllegalArgumentException] should be thrownBy SaveFormat(schemaVersion = 0, migrations = Seq.empty)
    an[IllegalArgumentException] should be thrownBy SaveFormat(schemaVersion = 2, migrations = Seq(EngineStep(from = 0)))
    an[IllegalArgumentException] should be thrownBy SaveFormat(schemaVersion = 2, migrations = Seq(EngineStep(from = 2)))
    an[IllegalArgumentException] should be thrownBy SaveFormat(
      schemaVersion = 3,
      migrations = Seq(EngineStep(from = 1), EngineStep(from = 1))
    )
  }

  private val settings = SaveScenarios.settings

  private def fixture(name: String): Array[Byte] =
    Using.resource(getClass.getResourceAsStream(s"/saves/$name"))(_.readAllBytes())

  private def sheds(): Simulation = {
    val simulation =
      Simulation.create(
        module = Sheds(),
        seed = 1L,
        spaces = Seq(SaveScenarios.space),
        settings = settings,
        maps = SortedMap(SaveScenarios.space -> Sheds.Yard)
      )
    def input(sequence: Long, action: CoreAction): InputAction =
      InputAction(
        tick = Tick(0L),
        player = PlayerId(1),
        sequence = sequence,
        space = SaveScenarios.space,
        payload = Payload.Core(action)
      )
    simulation.submit(
      Seq(
        input(1L, CoreAction.Place(entityType = "sheds.shed", origin = TileCoordinate(x = 6, y = 6), orientation = None)),
        input(2L, CoreAction.Demolish(TileRectangle(origin = TileCoordinate(x = 1, y = 1), width = 1, height = 1)))
      )
    ): Unit
    simulation.step()
    simulation
  }

  private def edited(edit: Save => Save): Array[Byte] =
    edit(Save.parseFrom(fixture("crates-v1.save"))).toByteArray

  private def withHeader(edit: SaveHeader => SaveHeader): Array[Byte] =
    edited(save => save.copy(header = save.header.map(edit)))

  private def rejects(
    bytes: Array[Byte],
    module: GameModule = Crates.Version2(),
    format: SaveFormat = SaveFormat.Current
  ): Assertion =
    an[IllegalArgumentException] should be thrownBy format.read(bytes = bytes, module = module, settings = settings)
}

object SaveFormatSpec {
  final class EngineStep(from: Int, change: Save => Save = identity) extends EngineMigration {
    override val fromSchema: Int = from

    override def migrate(save: Save): Save = change(save)
  }

  final class ModuleStep(from: Int) extends ModuleMigration {
    override val fromSchema: Int = from

    override def migrate(entityTypes: Vector[EntityTypeState]): Vector[EntityTypeState] = entityTypes
  }
}
