package io.github.sndnv.owe.api.entity

import io.github.sndnv.owe.api.entity.column.Column
import io.github.sndnv.owe.api.entity.column.ColumnWriter
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class EntityTypeSpec extends AnyFlatSpec with Matchers {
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
