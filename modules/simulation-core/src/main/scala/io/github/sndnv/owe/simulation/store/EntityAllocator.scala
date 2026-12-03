package io.github.sndnv.owe.simulation.store

import io.github.sndnv.owe.api.entity.EntityId
import io.github.sndnv.owe.simulation.SimulationState

import java.util.Arrays

final class EntityAllocator private[simulation] (
  private var generations: Array[Int],
  private var alive: Array[Boolean],
  private var free: Array[Int],
  private var freeCount: Int,
  private var highWater: Int
) {
  def allocate(): EntityId = {
    val index =
      if (freeCount > 0) {
        freeCount -= 1
        free(freeCount)
      } else {
        if (highWater == generations.length) grow()
        highWater += 1
        highWater - 1
      }
    alive(index) = true
    EntityId(index, generations(index))
  }

  def release(id: EntityId): Unit = {
    require(isAlive(id), s"Entity [${id.value}] is not alive")
    alive(id.index) = false
    if (id.generation < Int.MaxValue) {
      generations(id.index) = id.generation + 1
      free(freeCount) = id.index
      freeCount += 1
    }
  }

  private[simulation] def indexLimit: Int = highWater

  private[simulation] def state: SimulationState.Allocator =
    SimulationState.Allocator(
      generations = generations.iterator.take(highWater).toVector,
      free = free.iterator.take(freeCount).toVector
    )

  private[simulation] def liveId(index: Int): EntityId =
    if (alive(index)) EntityId(index, generations(index)) else EntityId.Empty

  def isAlive(id: EntityId): Boolean =
    id.index >= 0 && id.index < highWater && alive(id.index) && generations(id.index) == id.generation

  private def grow(): Unit = {
    val capacity = Math.multiplyExact(generations.length, 2)
    generations = Arrays.copyOf(generations, capacity)
    alive = Arrays.copyOf(alive, capacity)
    free = Arrays.copyOf(free, capacity)
  }
}

object EntityAllocator {
  def apply(initialCapacity: Int): EntityAllocator = {
    require(initialCapacity > 0, s"Initial capacity must be positive but [$initialCapacity] provided")
    new EntityAllocator(
      generations = new Array[Int](initialCapacity),
      alive = new Array[Boolean](initialCapacity),
      free = new Array[Int](initialCapacity),
      freeCount = 0,
      highWater = 0
    )
  }

  def restore(state: SimulationState.Allocator, live: Seq[EntityId], initialCapacity: Int): EntityAllocator = {
    require(initialCapacity > 0, s"Initial capacity must be positive but [$initialCapacity] provided")
    require(state.generations.forall(_ >= 0), "Entity generations must not be negative")
    val highWater = state.generations.size
    val capacity = Math.max(initialCapacity, highWater)
    val generations = Arrays.copyOf(state.generations.toArray, capacity)
    val alive = new Array[Boolean](capacity)
    live.foreach { id =>
      require(
        id.index >= 0 && id.index < highWater && generations(id.index) == id.generation,
        s"Entity [${id.value}] does not match the allocator state"
      )
      alive(id.index) = true
    }
    val released = (0 until highWater).filter(index => !alive(index) && generations(index) < Int.MaxValue)
    require(state.free.sorted == released, "The free list must hold each released index exactly once")
    new EntityAllocator(
      generations = generations,
      alive = alive,
      free = Arrays.copyOf(state.free.toArray, capacity),
      freeCount = state.free.size,
      highWater = highWater
    )
  }
}
