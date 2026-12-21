package io.github.sndnv.owe.simulation.movement

import io.github.sndnv.owe.api.core.Tick
import io.github.sndnv.owe.api.entity.EntityId
import io.github.sndnv.owe.api.movement.Goal
import io.github.sndnv.owe.api.movement.MovementStatus
import io.github.sndnv.owe.simulation.SimulationState
import it.unimi.dsi.fastutil.longs.LongRBTreeSet

import scala.collection.mutable

final class MovementTable(chunks: Int, chunkOf: Int => Int) {
  private val entries: mutable.TreeMap[EntityId, SimulationState.MovementEntry] = mutable.TreeMap.empty
  private val queue: mutable.TreeSet[(Int, Long, EntityId)] = mutable.TreeSet.empty
  private val located: Array[LongRBTreeSet] = Array.fill(chunks)(LongRBTreeSet())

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
    entries.contains(entity)

  def entryOf(entity: EntityId): SimulationState.MovementEntry =
    entries.getOrElse(entity, throw IllegalArgumentException(s"Entity [${entity.value}] does not move"))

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
    entries.remove(entity).foreach { entry =>
      unqueue(entry)
      located(chunkOf(entry.location)).remove(entity.value): Unit
    }

  def serve(budget: Int)(
    search: SimulationState.MovementEntry => (SimulationState.MovementEntry, Int)
  ): Vector[EntityId] = {
    val served = Vector.newBuilder[EntityId]
    var used = 0L
    while (used < budget && queue.nonEmpty) {
      val key = queue.head
      queue -= key
      val (updated, expanded) = search(entries(key._3))
      store(updated)
      used += expanded
      served += key._3
    }
    served.result()
  }

  def advance(move: SimulationState.MovementEntry => Motion.Advanced): Vector[Motion.Advanced] = {
    val moved = entries.values.filter(entry => MovementTable.Walking.contains(entry.status)).toVector.map(move)
    moved.foreach { advanced =>
      store(advanced.entry)
      if (advanced.entry.status == MovementStatus.Waiting) queue += keyOf(advanced.entry)
    }
    moved
  }

  def locatedAt(steps: Int => Boolean): Vector[EntityId] =
    entries.values.filter(entry => steps(entry.location)).map(_.entity).toVector

  def locatedIn(chunk: Int): Vector[EntityId] =
    located(chunk).toLongArray.toVector.map(EntityId.fromValue)

  def lose(entity: EntityId): Unit = {
    val entry = entryOf(entity)
    unqueue(entry)
    store(MovementTable.halted(entry = entry, status = MovementStatus.RoadLost))
  }

  def claim(limitOf: EntityId => Option[Int]): Vector[EntityId] = {
    val occupying = entries.values.flatMap(entry => limitOf(entry.entity).map(limit => (entry, limit))).toVector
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

  def state: Vector[SimulationState.MovementEntry] =
    entries.values.toVector

  def chunked: Vector[(Int, EntityId)] =
    located.indices.toVector.flatMap(chunk => locatedIn(chunk).map(entity => (chunk, entity)))

  def restore(stored: Vector[SimulationState.MovementEntry]): Unit =
    stored.foreach { entry =>
      store(entry)
      if (entry.status == MovementStatus.Waiting) queue += keyOf(entry)
    }

  private def store(entry: SimulationState.MovementEntry): Unit = {
    val previous = entries.put(entry.entity, entry)
    if (located(chunkOf(entry.location)).add(entry.entity.value))
      previous.foreach(earlier => located(chunkOf(earlier.location)).remove(entry.entity.value): Unit)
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
