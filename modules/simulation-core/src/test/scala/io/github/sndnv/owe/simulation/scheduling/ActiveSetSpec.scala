package io.github.sndnv.owe.simulation.scheduling

import io.github.sndnv.owe.api.entity.EntityId
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class ActiveSetSpec extends AnyFlatSpec with Matchers {
  "An ActiveSet" should "provide its entities in insertion order, growing as needed" in {
    val active = ActiveSet(initialCapacity = 1)
    val ids = List(EntityId(index = 1, generation = 0), EntityId(index = 2, generation = 3), EntityId(index = 5, generation = 1))

    ids.foreach(active.add)

    active.size shouldBe 3
    (0 until active.size).map(active(_)).toList shouldBe ids
  }

  it should "be reusable after being cleared" in {
    val active = ActiveSet(initialCapacity = 2)

    active.add(EntityId(index = 1, generation = 0))
    active.clear()
    active.add(EntityId(index = 4, generation = 0))

    active.size shouldBe 1
    active(0) shouldBe EntityId(index = 4, generation = 0)
  }

  it should "reject positions outside of its entities" in {
    val active = ActiveSet(initialCapacity = 4)

    active.add(EntityId(index = 1, generation = 0))

    an[IllegalArgumentException] should be thrownBy active(-1)
    an[IllegalArgumentException] should be thrownBy active(1)
  }
}
