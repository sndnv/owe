package io.github.sndnv.owe.api.entity

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class EntityIdSpec extends AnyFlatSpec with Matchers {
  "An EntityId" should "pack its generation in the high bits and its index in the low bits" in {
    val id = EntityId(index = 7, generation = 3)

    id.index shouldBe 7
    id.generation shouldBe 3
    id.value shouldBe ((3L << 32) | 7L)
  }

  it should "support the full index and generation range" in {
    val id = EntityId(index = Int.MaxValue, generation = Int.MaxValue)

    id.index shouldBe Int.MaxValue
    id.generation shouldBe Int.MaxValue
    id.value should be > 0L
  }

  it should "reject negative indices" in {
    an[IllegalArgumentException] should be thrownBy EntityId(index = -1, generation = 0)
  }

  it should "reject negative generations" in {
    an[IllegalArgumentException] should be thrownBy EntityId(index = 0, generation = -1)
  }

  it should "be ordered by index, then by generation" in {
    val ids = List(EntityId(index = 2, generation = 0), EntityId(index = 1, generation = 1), EntityId(index = 1, generation = 0))

    ids.sorted shouldBe List(
      EntityId(index = 1, generation = 0),
      EntityId(index = 1, generation = 1),
      EntityId(index = 2, generation = 0)
    )
  }

  it should "be compared by index, then by generation, with the empty value first" in {
    EntityId.compare(EntityId(index = 1, generation = 5), EntityId(index = 2, generation = 0)) should be < 0
    EntityId.compare(EntityId(index = 2, generation = 0), EntityId(index = 1, generation = 5)) should be > 0
    EntityId.compare(EntityId(index = 1, generation = 0), EntityId(index = 1, generation = 1)) should be < 0
    EntityId.compare(EntityId(index = 1, generation = 1), EntityId(index = 1, generation = 0)) should be > 0
    EntityId.compare(EntityId(index = 3, generation = 2), EntityId(index = 3, generation = 2)) shouldBe 0
    EntityId.compare(EntityId.Empty, EntityId(index = 0, generation = 0)) should be < 0
  }

  it should "support an empty value" in {
    EntityId.Empty.isEmpty shouldBe true
    EntityId(index = 0, generation = 0).isEmpty shouldBe false
  }

  it should "be created from valid values" in {
    EntityId.fromValue(EntityId(index = 7, generation = 3).value) shouldBe EntityId(index = 7, generation = 3)
    EntityId.fromValue(EntityId(index = 0, generation = 0).value) shouldBe EntityId(index = 0, generation = 0)
    EntityId.fromValue(EntityId(index = 0, generation = 3).value) shouldBe EntityId(index = 0, generation = 3)
    EntityId.fromValue(EntityId.Empty.value) shouldBe EntityId.Empty
  }

  it should "reject invalid values" in {
    an[IllegalArgumentException] should be thrownBy EntityId.fromValue(-2L)
    an[IllegalArgumentException] should be thrownBy EntityId.fromValue(1L << 31)
  }
}
