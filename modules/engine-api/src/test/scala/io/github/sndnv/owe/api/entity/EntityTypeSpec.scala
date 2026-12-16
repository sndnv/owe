package io.github.sndnv.owe.api.entity

import io.github.sndnv.owe.api.entity.column.Column
import io.github.sndnv.owe.api.entity.column.ColumnWriter
import io.github.sndnv.owe.api.map.Footprint
import io.github.sndnv.owe.api.movement.Movement
import io.github.sndnv.owe.api.placement.Placement
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class EntityTypeSpec extends AnyFlatSpec with Matchers {
  import EntityTypeSpec.MobileType
  import EntityTypeSpec.PlaceableType
  import EntityTypeSpec.SystemsType
  import EntityTypeSpec.TestType

  "An EntityType" should "provide its name and phase" in {
    TestType.name shouldBe "test.type"
    TestType.phase shouldBe Phase.Walkers
  }

  it should "list its columns in declaration order" in {
    TestType.columns.map(_.name) shouldBe List("count", "rate", "total", "since", "target", "active", "level")
    TestType.columns.map(_.owner).distinct shouldBe List(TestType.typeKey)
    TestType.typeKey.name shouldBe TestType.name
  }

  it should "assign column positions per storage kind, in declaration order" in {
    TestType.count.position shouldBe 0
    TestType.rate.position shouldBe 1
    TestType.level.position shouldBe 2
    TestType.total.position shouldBe 0
    TestType.since.position shouldBe 1
    TestType.target.position shouldBe 2
    TestType.active.position shouldBe 0
  }

  it should "declare columns written by their entities unless written by systems" in {
    TestType.columns.filter(_.writer == ColumnWriter.Systems).map(_.name) shouldBe List("level")
    TestType.columns.count(_.writer == ColumnWriter.Entity) shouldBe 6
    SystemsType.columns.map(_.writer).distinct shouldBe List(ColumnWriter.Systems)
  }

  it should "provide defaults for long-backed columns" in {
    TestType.total.default shouldBe 0L
    TestType.since.default shouldBe 0L
    TestType.target.default shouldBe EntityId.Empty.value
  }

  it should "not be placeable unless it has a placement" in {
    TestType.placement shouldBe None
    TestType.engineColumns shouldBe None
  }

  it should "not move unless it has a movement" in {
    TestType.movement shouldBe None
    MobileType(Phase.Walkers).movement shouldBe Some(Movement(profile = "test.walker", speed = 64))
  }

  "A mobile EntityType" should "be updated in the walker phase" in {
    an[IllegalArgumentException] should be thrownBy MobileType(Phase.Terrain)
    an[IllegalArgumentException] should be thrownBy MobileType(Phase.Buildings)
  }

  it should "not be placeable" in {
    an[IllegalArgumentException] should be thrownBy MobileType(
      typePhase = Phase.Walkers,
      typePlacement = Some(Placement(Vector(Placement.Variant(Footprint.rectangle(width = 1, height = 1)))))
    )
  }

  "A placeable EntityType" should "declare the engine's columns before its own" in {
    val columns = PlaceableType.engineColumns.map(_.all).getOrElse(Seq.empty)

    PlaceableType.columns.map(_.name) shouldBe List(
      "owe.origin",
      "owe.orientation",
      "owe.variant",
      "owe.faction",
      "owe.parent",
      "owe.slot",
      "count"
    )
    PlaceableType.columns.take(6) shouldBe columns
    columns.map(_.writer).distinct shouldBe Seq(ColumnWriter.Engine)
    PlaceableType.engineColumns.map(_.parent.default) shouldBe Some(EntityId.Empty.value)
    PlaceableType.count.position shouldBe 5
  }
}

object EntityTypeSpec {
  object TestType extends EntityType(name = "test.type", phase = Phase.Walkers) {
    val count: Column.OfInt = intColumn("count")
    val rate: Column.OfFixed = fixedColumn("rate")
    val total: Column.OfLong = longColumn("total")
    val since: Column.OfTick = tickColumn("since")
    val target: Column.OfEntityId = entityColumn("target")
    val active: Column.OfBoolean = booleanColumn("active")
    val level: Column.OfInt = intColumn("level", ColumnWriter.Systems)

    override def update(context: EntityContext.Update): WakeRequest = WakeRequest.Never
  }

  object PlaceableType
      extends EntityType(
        name = "test.placeable",
        phase = Phase.Buildings,
        placement = Some(Placement(Vector(Placement.Variant(Footprint.rectangle(width = 2, height = 1)))))
      ) {
    val count: Column.OfInt = intColumn("count")

    override def update(context: EntityContext.Update): WakeRequest = WakeRequest.Never
  }

  class MobileType(typePhase: Phase, typePlacement: Option[Placement] = None)
      extends EntityType(
        name = "test.mobile",
        phase = typePhase,
        placement = typePlacement,
        movement = Some(Movement(profile = "test.walker", speed = 64))
      ) {
    override def update(context: EntityContext.Update): WakeRequest = WakeRequest.Never
  }

  object SystemsType extends EntityType(name = "test.systems", phase = Phase.Terrain) {
    val count: Column.OfInt = intColumn("count", ColumnWriter.Systems)
    val rate: Column.OfFixed = fixedColumn("rate", ColumnWriter.Systems)
    val total: Column.OfLong = longColumn("total", ColumnWriter.Systems)
    val since: Column.OfTick = tickColumn("since", ColumnWriter.Systems)
    val target: Column.OfEntityId = entityColumn("target", ColumnWriter.Systems)
    val active: Column.OfBoolean = booleanColumn("active", ColumnWriter.Systems)

    override def update(context: EntityContext.Update): WakeRequest = WakeRequest.Never
  }
}
