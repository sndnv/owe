package io.github.sndnv.owe.simulation.scheduling

import io.github.sndnv.owe.api.core.Tick
import io.github.sndnv.owe.api.entity.EntityId
import io.github.sndnv.owe.api.entity.WakeRequest

import java.util.Arrays

final class Scheduler(wheelSize: Int, start: Tick, initialCapacity: Int) {
  require(
    wheelSize > 0 && (wheelSize & (wheelSize - 1)) == 0,
    s"Wheel size must be a positive power of two but [$wheelSize] provided"
  )
  require(initialCapacity > 0, s"Initial capacity must be positive but [$initialCapacity] provided")

  private val Unscheduled: Long = -1L
  private val mask: Long = (wheelSize - 1).toLong

  private val bucketIds: Array[Array[Long]] = Array.fill(wheelSize)(new Array[Long](1))
  private val bucketTicks: Array[Array[Long]] = Array.fill(wheelSize)(new Array[Long](1))
  private val bucketSizes: Array[Int] = new Array[Int](wheelSize)

  private var owners: Array[Long] = Array.fill(initialCapacity)(EntityId.Empty.value)
  private var scheduled: Array[Long] = Array.fill(initialCapacity)(Unscheduled)
  private var notified: Array[Boolean] = new Array[Boolean](initialCapacity)
  private var notifiedIds: Array[Long] = new Array[Long](initialCapacity)
  private var notifiedCount: Int = 0
  private var due: Array[Int] = new Array[Int](initialCapacity)
  private var dueCount: Int = 0
  private var next: Long = start.value

  private val active: ActiveSet = ActiveSet(initialCapacity)

  def request(id: EntityId, wakeRequest: WakeRequest): Unit = {
    own(id)
    if (wakeRequest.isTimed) {
      val tick = wakeRequest.tick.value
      require(tick >= next, s"Wake-up tick [$tick] for entity [${id.value}] is before the next tick [$next]")
      if (scheduled(id.index) != tick) {
        scheduled(id.index) = tick
        enqueue(id, tick)
      }
    } else scheduled(id.index) = Unscheduled
  }

  def notify(id: EntityId): Unit = {
    own(id)
    if (!notified(id.index)) {
      notified(id.index) = true
      if (notifiedCount == notifiedIds.length) notifiedIds = Arrays.copyOf(notifiedIds, Math.multiplyExact(notifiedCount, 2))
      notifiedIds(notifiedCount) = id.value
      notifiedCount += 1
    }
  }

  def cancel(id: EntityId): Unit =
    if (id.index < owners.length && owners(id.index) == id.value) {
      owners(id.index) = EntityId.Empty.value
      scheduled(id.index) = Unscheduled
      notified(id.index) = false
    }

  private[simulation] def wakes: Vector[(EntityId, Tick)] =
    owners.indices
      .filter(scheduled(_) != Unscheduled)
      .map(index => (EntityId.fromValue(owners(index)), Tick(scheduled(index))))
      .toVector

  private[simulation] def notifications: Vector[EntityId] =
    owners.indices.filter(notified(_)).map(index => EntityId.fromValue(owners(index))).toVector

  def activate(tick: Tick): ActiveSet = {
    require(tick.value == next, s"Expected tick [$next] but [${tick.value}] provided")
    next += 1
    dueCount = 0
    collectTimers(tick.value)
    collectNotifications()
    Arrays.sort(due, 0, dueCount)
    active.clear()
    var position = 0
    while (position < dueCount) {
      if (position == 0 || due(position) != due(position - 1)) active.add(EntityId.fromValue(owners(due(position))))
      position += 1
    }
    active
  }

  private def collectTimers(tick: Long): Unit = {
    val bucket = (tick & mask).toInt
    val ids = bucketIds(bucket)
    val ticks = bucketTicks(bucket)
    var kept = 0
    var position = 0
    while (position < bucketSizes(bucket)) {
      val index = EntityId.fromValue(ids(position)).index
      if (owners(index) == ids(position) && scheduled(index) == ticks(position))
        if (ticks(position) == tick) {
          scheduled(index) = Unscheduled
          addDue(index)
        } else {
          ids(kept) = ids(position)
          ticks(kept) = ticks(position)
          kept += 1
        }
      position += 1
    }
    bucketSizes(bucket) = kept
  }

  private def collectNotifications(): Unit = {
    var position = 0
    while (position < notifiedCount) {
      val index = EntityId.fromValue(notifiedIds(position)).index
      if (owners(index) == notifiedIds(position) && notified(index)) {
        notified(index) = false
        addDue(index)
      }
      position += 1
    }
    notifiedCount = 0
  }

  private def addDue(index: Int): Unit = {
    if (dueCount == due.length) due = Arrays.copyOf(due, Math.multiplyExact(dueCount, 2))
    due(dueCount) = index
    dueCount += 1
  }

  private def enqueue(id: EntityId, tick: Long): Unit = {
    val bucket = (tick & mask).toInt
    val size = bucketSizes(bucket)
    if (size == bucketIds(bucket).length) {
      bucketIds(bucket) = Arrays.copyOf(bucketIds(bucket), Math.multiplyExact(size, 2))
      bucketTicks(bucket) = Arrays.copyOf(bucketTicks(bucket), Math.multiplyExact(size, 2))
    }
    bucketIds(bucket)(size) = id.value
    bucketTicks(bucket)(size) = tick
    bucketSizes(bucket) = size + 1
  }

  private def own(id: EntityId): Unit = {
    require(!id.isEmpty, "The empty entity ID cannot be scheduled")
    if (id.index >= owners.length) grow(id.index)
    require(
      owners(id.index) == EntityId.Empty.value || owners(id.index) == id.value,
      s"Entity index [${id.index}] is owned by [${owners(id.index)}], not by [${id.value}]"
    )
    owners(id.index) = id.value
  }

  private def grow(index: Int): Unit = {
    val previous = owners.length
    val capacity = Math.max(Math.multiplyExact(previous, 2), Math.addExact(index, 1))
    owners = Arrays.copyOf(owners, capacity)
    scheduled = Arrays.copyOf(scheduled, capacity)
    notified = Arrays.copyOf(notified, capacity)
    Arrays.fill(owners, previous, capacity, EntityId.Empty.value)
    Arrays.fill(scheduled, previous, capacity, Unscheduled)
  }
}
