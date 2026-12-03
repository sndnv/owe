package io.github.sndnv.owe.runtime.save

import com.google.protobuf.ByteString
import com.google.protobuf.InvalidProtocolBufferException
import io.github.sndnv.owe.api.entity.EntityId
import io.github.sndnv.owe.api.module.GameModule
import io.github.sndnv.owe.api.module.migration.ColumnState
import io.github.sndnv.owe.api.module.migration.EntityTypeState
import io.github.sndnv.owe.api.module.migration.ModuleMigration
import io.github.sndnv.owe.game.testbed.TestbedModule
import io.github.sndnv.owe.protocol.save.ColumnKind
import io.github.sndnv.owe.protocol.save.Save
import io.github.sndnv.owe.protocol.save.SaveHeader
import io.github.sndnv.owe.simulation.SimulationSettings
import org.scalatest.Assertion
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import java.util.HexFormat
import scala.collection.mutable
import scala.util.Using

class SaveFormatSpec extends AnyFlatSpec with Matchers {
  import SaveFormatSpec.EngineStep
  import SaveFormatSpec.ModuleStep

  "A SaveFormat" should "write the engine's and the module's versions into the header" in {
    Save.parseFrom(SaveFormat.Current.write(SaveScenarios.crates())).getHeader shouldBe SaveHeader(
      engineSchema = 1,
      engineBehavior = 1,
      module = "crates",
      moduleSchema = 1,
      moduleBehavior = 1,
      configHash = SaveFormat.ConfigHash,
      episode = "",
      seed = 5L
    )
    HexFormat.of().formatHex(SaveFormat.ConfigHash.toByteArray) shouldBe
      "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855"
  }

  it should "load saves that continue exactly like the original simulation" in {
    val module = TestbedModule(clusters = 2)
    val original = SaveScenarios.testbed(module)
    original.snapshot().allocator.free should not be sorted

    val loaded = SaveFormat.Current.read(
      SaveFormat.Current.write(original),
      module,
      SimulationSettings(partitions = 3, wheelSize = 16, initialCapacity = 8)
    )

    loaded.simulation.snapshot() shouldBe original.snapshot()
    loaded.behaviorChanged shouldBe false

    (0 until 200).foreach { _ =>
      original.step()
      loaded.simulation.step()
    }

    SaveFormat.Current.write(loaded.simulation) shouldBe SaveFormat.Current.write(original)
  }

  it should "read a stored testbed save and write it back unchanged" in {
    val stored = fixture("testbed-v1.save")

    SaveFormat.Current.write(SaveFormat.Current.read(stored, TestbedModule(clusters = 2), settings).simulation) shouldBe stored
  }

  it should "migrate stored saves through the module's migrations" in {
    val loaded = SaveFormat.Current.read(fixture("crates-v1.save"), Crates.Version2(), settings)
    val crates =
      Vector(EntityId(index = 0, generation = 0), EntityId(index = 1, generation = 0), EntityId(index = 2, generation = 0))

    loaded.header.moduleSchema shouldBe 1
    loaded.behaviorChanged shouldBe false
    loaded.simulation.snapshot().entityTypes shouldBe Vector(
      EntityTypeState(
        "crates.crate",
        crates,
        Vector(
          ColumnState.LongValues("amount", Vector(0L, 4L, 7L)),
          ColumnState.EntityIdValues("owner", Vector(EntityId.Empty, crates(0), crates(0))),
          ColumnState.BooleanValues("closed", Vector(false, true, true))
        )
      ),
      EntityTypeState("crates.pallet", Vector.empty, Vector(ColumnState.IntValues("load", Vector.empty)))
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

    val loaded = format.read(fixture("crates-v1.save"), Crates.Version1(), settings)

    applied.toList shouldBe List(1, 2)
    loaded.simulation.snapshot().seed shouldBe 60L
    loaded.header.engineSchema shouldBe 1
  }

  it should "flag saves written under older behavior or another configuration" in {
    val stored = fixture("crates-v1.save")

    SaveFormat.Current.read(withHeader(_.copy(engineBehavior = 0)), Crates.Version2(), settings).behaviorChanged shouldBe true
    SaveFormat.Current.read(stored, Crates.Version2(behavior = 2), settings).behaviorChanged shouldBe true
    SaveFormat.Current
      .read(withHeader(_.copy(configHash = ByteString.copyFromUtf8("other"))), Crates.Version2(), settings)
      .behaviorChanged shouldBe true
    SaveFormat.Current.read(stored, Crates.Version2(), settings).behaviorChanged shouldBe false
  }

  it should "reject saves it cannot read" in {
    val stored = fixture("crates-v1.save")

    rejects(edited(_.copy(header = None)))
    rejects(withHeader(_.copy(engineSchema = 2)))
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
    a[InvalidProtocolBufferException] should be thrownBy SaveFormat.Current.read(Array[Byte](-1), Crates.Version2(), settings)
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

  private def edited(edit: Save => Save): Array[Byte] =
    edit(Save.parseFrom(fixture("crates-v1.save"))).toByteArray

  private def withHeader(edit: SaveHeader => SaveHeader): Array[Byte] =
    edited(save => save.copy(header = save.header.map(edit)))

  private def rejects(
    bytes: Array[Byte],
    module: GameModule = Crates.Version2(),
    format: SaveFormat = SaveFormat.Current
  ): Assertion =
    an[IllegalArgumentException] should be thrownBy format.read(bytes, module, settings)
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
