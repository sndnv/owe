package io.github.sndnv.owe.simulation.store

import io.github.sndnv.owe.api.entity.EntityId
import io.github.sndnv.owe.simulation.SimulationState
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class EntityAllocatorSpec extends AnyFlatSpec with Matchers {
  "An EntityAllocator" should "allocate new indices with the first generation" in {
    val allocator = EntityAllocator(initialCapacity = 4)

    List.fill(3)(allocator.allocate()) shouldBe List(
      EntityId(index = 0, generation = 0),
      EntityId(index = 1, generation = 0),
      EntityId(index = 2, generation = 0)
    )
  }

  it should "grow past its initial capacity" in {
    val allocator = EntityAllocator(initialCapacity = 1)

    List.fill(3)(allocator.allocate()).map(_.index) shouldBe List(0, 1, 2)
  }

  it should "reuse released indices in last-in, first-out order, with the next generation" in {
    val allocator = EntityAllocator(initialCapacity = 4)
    val first = allocator.allocate()
    val second = allocator.allocate()
    val third = allocator.allocate()

    allocator.release(first)
    allocator.release(second)

    List.fill(3)(allocator.allocate()) shouldBe List(
      EntityId(index = second.index, generation = 1),
      EntityId(index = first.index, generation = 1),
      EntityId(index = third.index + 1, generation = 0)
    )
  }

  it should "track which entities are alive" in {
    val allocator = EntityAllocator(initialCapacity = 4)
    val first = allocator.allocate()

    allocator.isAlive(first) shouldBe true
    allocator.isAlive(EntityId(index = 1, generation = 0)) shouldBe false
    allocator.isAlive(EntityId.Empty) shouldBe false

    allocator.release(first)

    allocator.isAlive(first) shouldBe false
    allocator.isAlive(EntityId(index = first.index, generation = 1)) shouldBe false

    val reused = allocator.allocate()

    allocator.isAlive(reused) shouldBe true
    allocator.isAlive(first) shouldBe false
  }

  it should "not consider the index after the last allocated one alive when full" in {
    val allocator = EntityAllocator(initialCapacity = 2)
    List.fill(2)(allocator.allocate())

    allocator.isAlive(EntityId(index = 2, generation = 0)) shouldBe false
  }

  it should "reject releasing entities that are not alive" in {
    val allocator = EntityAllocator(initialCapacity = 4)
    val first = allocator.allocate()

    allocator.release(first)

    an[IllegalArgumentException] should be thrownBy allocator.release(first)
    an[IllegalArgumentException] should be thrownBy allocator.release(EntityId(index = 3, generation = 0))
  }

  it should "retire indices that reach the last generation" in {
    val allocator = new EntityAllocator(
      generations = Array(Int.MaxValue),
      alive = Array(true),
      free = Array(0),
      freeCount = 0,
      highWater = 1
    )
    val last = EntityId(index = 0, generation = Int.MaxValue)

    allocator.release(last)

    allocator.isAlive(last) shouldBe false
    allocator.allocate() shouldBe EntityId(index = 1, generation = 0)
  }

  it should "reject non-positive initial capacities" in {
    an[IllegalArgumentException] should be thrownBy EntityAllocator(initialCapacity = 0)
  }

  it should "reject restored live entities whose generation doesn't match" in {
    val state = SimulationState.Allocator(generations = Vector(1, 0), free = Vector(1))

    EntityAllocator
      .restore(state = state, live = Seq(EntityId(index = 0, generation = 1)), initialCapacity = 4)
      .isAlive(EntityId(index = 0, generation = 1)) shouldBe true

    an[IllegalArgumentException] should be thrownBy EntityAllocator.restore(
      state = state,
      live = Seq(EntityId(index = 0, generation = 0)),
      initialCapacity = 4
    )
  }

  it should "reject restoring the empty entity ID as alive" in {
    an[IllegalArgumentException] should be thrownBy EntityAllocator.restore(
      state = SimulationState.Allocator(generations = Vector(0), free = Vector.empty),
      live = Seq(EntityId.Empty),
      initialCapacity = 4
    )
  }

  it should "reject restored live entities beyond the allocated indices" in {
    val state = SimulationState.Allocator(generations = Vector(0), free = Vector.empty)

    EntityAllocator
      .restore(state = state, live = Seq(EntityId(index = 0, generation = 0)), initialCapacity = 4)
      .isAlive(EntityId(index = 0, generation = 0)) shouldBe true

    an[IllegalArgumentException] should be thrownBy EntityAllocator.restore(
      state = state,
      live = Seq(EntityId(index = 0, generation = 0), EntityId(index = 1, generation = 0)),
      initialCapacity = 4
    )
  }
}
