package io.github.sndnv.owe.simulation.scheduling

import io.github.sndnv.owe.api.entity.EntityId

import java.util.Arrays

final class ActiveSet private[simulation] (initialCapacity: Int) {
  private var ids: Array[Long] = new Array[Long](initialCapacity)
  private var count: Int = 0

  def size: Int = count

  def apply(position: Int): EntityId = {
    require(position >= 0 && position < count, s"Position [$position] is outside of the active set [0, $count)")
    EntityId.fromValue(ids(position))
  }

  private[simulation] def clear(): Unit =
    count = 0

  private[simulation] def add(id: EntityId): Unit = {
    if (count == ids.length) ids = Arrays.copyOf(ids, Math.multiplyExact(ids.length, 2))
    ids(count) = id.value
    count += 1
  }
}
