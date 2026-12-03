package io.github.sndnv.owe.simulation.store

import io.github.sndnv.owe.api.entity.Phase
import io.github.sndnv.owe.api.entity.column.Column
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
}
