package io.github.sndnv.owe.simulation.store

import io.github.sndnv.owe.api.entity.EntityType
import io.github.sndnv.owe.api.entity.Phase
import io.github.sndnv.owe.api.entity.column.Column
import io.github.sndnv.owe.api.entity.column.ColumnWriter
import io.github.sndnv.owe.api.map.Footprint
import io.github.sndnv.owe.api.map.TileOffset
import io.github.sndnv.owe.api.placement.Placement
import io.github.sndnv.owe.simulation.map.TestPlaceables
import io.github.sndnv.owe.simulation.store.TestEntityTypes.House
import io.github.sndnv.owe.simulation.store.TestEntityTypes.Inert
import io.github.sndnv.owe.simulation.store.TestEntityTypes.Shop
import io.github.sndnv.owe.simulation.store.TestEntityTypes.Tree
import io.github.sndnv.owe.simulation.store.TestEntityTypes.Walker
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class EntityTypeRegistrySpec extends AnyFlatSpec with Matchers {
  import EntityTypeRegistrySpec.Duplicate
  import EntityTypeRegistrySpec.DuplicateColumns
  import EntityTypeRegistrySpec.compound
  import EntityTypeRegistrySpec.ReservedName
  import EntityTypeRegistrySpec.ReservedWriter
  import EntityTypeRegistrySpec.Unnamed
  import EntityTypeRegistrySpec.UnnamedColumn

  "An EntityTypeRegistry" should "keep entity types in registration order" in {
    registry.types shouldBe Vector(Tree, House, Shop, Walker)
  }

  it should "find entity types by name" in {
    registry.byName.get("test.shop") shouldBe Some(Shop)
    registry.byName.keys.toList shouldBe List("test.house", "test.shop", "test.tree", "test.walker")
  }

  it should "provide the registration index of entity types" in {
    registry.indexOf(Tree) shouldBe 0
    registry.indexOf(Walker) shouldBe 3
  }

  it should "reject entity types that are not registered" in {
    an[IllegalArgumentException] should be thrownBy EntityTypeRegistry(Seq(House)).indexOf(Walker)
  }

  it should "reject empty entity type names" in {
    an[IllegalArgumentException] should be thrownBy EntityTypeRegistry(Seq(House, Unnamed))
  }

  it should "reject duplicate entity type names" in {
    an[IllegalArgumentException] should be thrownBy EntityTypeRegistry(Seq(House, Duplicate))
    an[IllegalArgumentException] should be thrownBy EntityTypeRegistry(Seq(House, House))
  }

  it should "reject empty column names" in {
    an[IllegalArgumentException] should be thrownBy EntityTypeRegistry(Seq(UnnamedColumn))
  }

  it should "reject duplicate column names" in {
    an[IllegalArgumentException] should be thrownBy EntityTypeRegistry(Seq(DuplicateColumns))
  }

  it should "reserve the engine's column names and writer for placeable types" in {
    an[IllegalArgumentException] should be thrownBy EntityTypeRegistry(Seq(ReservedName))
    an[IllegalArgumentException] should be thrownBy EntityTypeRegistry(Seq(ReservedWriter))
    EntityTypeRegistry(TestPlaceables.all).types.flatMap(_.engineColumns).size shouldBe 3
  }

  it should "reject slots that allow unknown or unplaceable entity types" in {
    an[IllegalArgumentException] should be thrownBy EntityTypeRegistry(Seq(compound("test.unknown-slot", "test.unknown")))
    an[IllegalArgumentException] should be thrownBy EntityTypeRegistry(Seq(compound("test.inert-slot", "test.house"), House))
    noException should be thrownBy EntityTypeRegistry(
      Seq(
        compound(typeName = "test.wall-slot", child = "test.wall", assembly = Placement.Assembly.Atomic),
        TestPlaceables.Wall
      )
    )
  }

  it should "reject atomic structures that fill their slots with atomic structures" in {
    an[IllegalArgumentException] should be thrownBy EntityTypeRegistry(
      Seq(
        compound(typeName = "test.outer", child = "test.inner", assembly = Placement.Assembly.Atomic),
        compound(typeName = "test.inner", child = "test.wall", assembly = Placement.Assembly.Atomic),
        TestPlaceables.Wall
      )
    )
  }

  private val registry = EntityTypeRegistry(TestEntityTypes.all)
}

object EntityTypeRegistrySpec {
  object Unnamed extends Inert(typeName = "", typePhase = Phase.Terrain)

  object Duplicate extends Inert(typeName = "test.house", typePhase = Phase.Walkers)

  object UnnamedColumn extends Inert(typeName = "test.unnamed-column", typePhase = Phase.Terrain) {
    val unnamed: Column.OfInt = intColumn("")
  }

  object DuplicateColumns extends Inert(typeName = "test.duplicate-columns", typePhase = Phase.Terrain) {
    val first: Column.OfInt = intColumn("value")
    val second: Column.OfInt = intColumn("value")
  }

  object ReservedName extends Inert(typeName = "test.reserved-name", typePhase = Phase.Terrain) {
    val origin: Column.OfInt = intColumn("owe.origin")
  }

  object ReservedWriter extends Inert(typeName = "test.reserved-writer", typePhase = Phase.Terrain) {
    val origin: Column.OfInt = intColumn("origin", ColumnWriter.Engine)
  }

  final class Compound(typeName: String, child: String, assembly: Placement.Assembly)
      extends TestPlaceables.Idle(
        typeName = typeName,
        typePhase = Phase.Terrain,
        typePlacement = Some(
          Placement(
            Vector(
              Placement.Variant(
                Footprint.rectangle(width = 1, height = 1),
                slots = Vector(Placement.Slot(TileOffset(1, 0), Vector(child)))
              )
            ),
            assembly = assembly
          )
        )
      )

  def compound(typeName: String, child: String, assembly: Placement.Assembly = Placement.Assembly.Slotted): EntityType =
    Compound(typeName = typeName, child = child, assembly = assembly)
}
