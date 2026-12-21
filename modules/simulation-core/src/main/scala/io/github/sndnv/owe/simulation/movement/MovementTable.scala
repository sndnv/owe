package io.github.sndnv.owe.simulation.movement

import io.github.sndnv.owe.api.core.Tick
import io.github.sndnv.owe.api.entity.EntityId
import io.github.sndnv.owe.api.movement.Goal
import io.github.sndnv.owe.api.movement.MovementStatus
import io.github.sndnv.owe.simulation.SimulationState
import it.unimi.dsi.fastutil.longs.LongRBTreeSet
import it.unimi.dsi.fastutil.objects.ObjectArrayList

import java.util.BitSet
import scala.collection.immutable.SortedSet
import scala.collection.mutable

final class MovementTable(
  chunks: Int,
  chunkOf: Int => Int,
  fieldKeyOf: SimulationState.MovementEntry => Option[FlowFields.Key]
) {
  private val slots: ObjectArrayList[SimulationState.MovementEntry] = ObjectArrayList()
  private val occupied: BitSet = BitSet()
  private val queue: mutable.TreeSet[(Int, Long, EntityId)] = mutable.TreeSet.empty
  private val located: Array[LongRBTreeSet] = Array.fill(chunks)(LongRBTreeSet())
  private val counted: ObjectArrayList[Option[FlowFields.Key]] = ObjectArrayList()
  private val followers: mutable.TreeMap[FlowFields.Key, Int] = mutable.TreeMap.empty

  def locate(entity: EntityId, location: Int): Unit =
    store(
      SimulationState.MovementEntry(
        entity = entity,
        location = location,
        status = MovementStatus.Idle,
        goal = None,
        shared = false,
        priority = 0,
        requested = Tick(0L),
        target = EntityId.Empty,
        path = Vector.empty,
        versions = Vector.empty,
        step = 0,
        progress = 0,
        walks = 0,
        roam = None,
        held = false,
        denied = 0
      )
    )

  def contains(entity: EntityId): Boolean =
    !entity.isEmpty && occupied.get(entity.index) && slots.get(entity.index).entity.value == entity.value

  def entryOf(entity: EntityId): SimulationState.MovementEntry =
    if (contains(entity)) slots.get(entity.index)
    else throw IllegalArgumentException(s"Entity [${entity.value}] does not move")

  def request(entity: EntityId, goal: Goal, priority: Int, shared: Boolean, tick: Tick): Unit = {
    val entry = entryOf(entity)
    unqueue(entry)
    val waiting = entry.copy(
      status = MovementStatus.Waiting,
      goal = Some(goal),
      shared = shared,
      priority = priority,
      requested = tick,
      target = EntityId.Empty,
      path = Vector.empty,
      versions = Vector.empty,
      step = 0,
      progress = 0,
      roam = None,
      held = false,
      denied = 0
    )
    store(waiting)
    queue += keyOf(waiting)
  }

  def roam(entry: SimulationState.MovementEntry): Unit = {
    unqueue(entryOf(entry.entity))
    store(entry)
  }

  def remove(entity: EntityId): Unit =
    if (contains(entity)) {
      val entry = slots.get(entity.index)
      occupied.clear(entity.index)
      unqueue(entry)
      located(chunkOf(entry.location)).remove(entity.value): Unit
      recount(slot = entity.index, entry = None)
    }

  def serve(budget: Int)(
    search: SimulationState.MovementEntry => (SimulationState.MovementEntry, Int)
  ): Vector[EntityId] = {
    val served = Vector.newBuilder[EntityId]
    var used = 0L
    while (used < budget && queue.nonEmpty) {
      val key = queue.head
      queue -= key
      val (updated, expanded) = search(entryOf(key._3))
      store(updated)
      used += expanded
      served += key._3
    }
    served.result()
  }

  def advance(move: SimulationState.MovementEntry => Motion.Advanced): Vector[Motion.Advanced] = {
    val moved = collect(entry => MovementTable.Walking.contains(entry.status)).map(move)
    moved.foreach { advanced =>
      store(advanced.entry)
      if (advanced.entry.status == MovementStatus.Waiting) queue += keyOf(advanced.entry)
    }
    moved
  }

  def locatedAt(steps: SortedSet[Int]): Vector[EntityId] =
    steps.toVector
      .map(chunkOf)
      .distinct
      .flatMap(locatedIn)
      .filter(entity => steps.contains(entryOf(entity).location))
      .sorted

  def locatedIn(chunk: Int): Vector[EntityId] =
    located(chunk).toLongArray.toVector.map(EntityId.fromValue)

  def lose(entity: EntityId): Unit = {
    val entry = entryOf(entity)
    unqueue(entry)
    store(MovementTable.halted(entry = entry, status = MovementStatus.RoadLost))
  }

  def claim(limitOf: EntityId => Option[Int]): Vector[EntityId] = {
    val occupying = state.flatMap(entry => limitOf(entry.entity).map(limit => (entry, limit)))
    val taken = mutable.TreeSet.from(occupying.flatMap { (entry, _) =>
      entry.location +: Option.when(entry.held)(entry.path(entry.step + 1)).toVector
    })
    occupying
      .filter((entry, _) => MovementTable.Walking.contains(entry.status) && !entry.held)
      .flatMap { (entry, limit) =>
        if (taken.add(entry.path(entry.step + 1))) {
          store(entry.copy(held = true, denied = 0))
          None
        } else if (entry.denied + 1 < limit) {
          store(entry.copy(denied = entry.denied + 1))
          None
        } else {
          store(MovementTable.halted(entry = entry, status = MovementStatus.Blocked))
          Some(entry.entity)
        }
      }
  }

  def queued: Vector[EntityId] =
    queue.toVector.map(_._3)

  def fieldKeys: Vector[FlowFields.Key] =
    followers.keys.toVector

  def state: Vector[SimulationState.MovementEntry] =
    collect(_ => true)

  def chunked: Vector[(Int, EntityId)] =
    located.indices.toVector.flatMap(chunk => locatedIn(chunk).map(entity => (chunk, entity)))

  def restore(stored: Vector[SimulationState.MovementEntry]): Unit =
    stored.foreach { entry =>
      store(entry)
      if (entry.status == MovementStatus.Waiting) queue += keyOf(entry)
    }

  private def store(entry: SimulationState.MovementEntry): Unit = {
    val slot = entry.entity.index
    val previous = Option.when(occupied.get(slot))(slots.get(slot))
    require(
      previous.forall(_.entity.value == entry.entity.value),
      s"Entity [${entry.entity.value}] cannot move while another entity holds slot [$slot]"
    )
    if (slots.size <= slot) slots.size(slot + 1)
    slots.set(slot, entry): Unit
    occupied.set(slot)
    if (located(chunkOf(entry.location)).add(entry.entity.value))
      previous.foreach(earlier => located(chunkOf(earlier.location)).remove(entry.entity.value): Unit)
    if (previous.forall(earlier => !MovementTable.keepsField(earlier = earlier, entry = entry)))
      recount(slot = slot, entry = Some(entry))
  }

  private def recount(slot: Int, entry: Option[SimulationState.MovementEntry]): Unit = {
    while (counted.size <= slot) counted.add(None): Unit
    counted.get(slot).foreach(key => followers.updateWith(key)(_.map(_ - 1).filter(_ > 0)): Unit)
    val key = entry.filter(found => MovementTable.follows(found.status)).flatMap(fieldKeyOf)
    key.foreach(found => followers(found) = followers.getOrElse(found, 0) + 1)
    counted.set(slot, key): Unit
  }

  private def collect(keep: SimulationState.MovementEntry => Boolean): Vector[SimulationState.MovementEntry] = {
    val found = Vector.newBuilder[SimulationState.MovementEntry]
    var slot = occupied.nextSetBit(0)
    while (slot >= 0) {
      val entry = slots.get(slot)
      if (keep(entry)) found += entry: Unit
      slot = occupied.nextSetBit(slot + 1)
    }
    found.result()
  }

  private def unqueue(entry: SimulationState.MovementEntry): Unit =
    queue -= keyOf(entry)

  private def keyOf(entry: SimulationState.MovementEntry): (Int, Long, EntityId) =
    (entry.priority, entry.requested.value, entry.entity)
}

object MovementTable {
  val Walking: Vector[MovementStatus] = Vector(MovementStatus.Moving, MovementStatus.Roaming)

  val Woken: Vector[MovementStatus] =
    Vector(MovementStatus.Arrived, MovementStatus.Failed, MovementStatus.GoalLost, MovementStatus.RoadLost)

  private def follows(status: MovementStatus): Boolean =
    status == MovementStatus.Waiting || status == MovementStatus.Moving

  private def keepsField(earlier: SimulationState.MovementEntry, entry: SimulationState.MovementEntry): Boolean =
    earlier.goal.eq(entry.goal) && earlier.shared == entry.shared && follows(earlier.status) == follows(entry.status)

  private def halted(entry: SimulationState.MovementEntry, status: MovementStatus): SimulationState.MovementEntry =
    entry.copy(
      status = status,
      path = Vector.empty,
      versions = Vector.empty,
      step = 0,
      progress = 0,
      roam = None,
      held = false,
      denied = 0
    )
}
