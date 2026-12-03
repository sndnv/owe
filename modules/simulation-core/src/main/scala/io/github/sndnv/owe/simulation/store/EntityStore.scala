package io.github.sndnv.owe.simulation.store

import io.github.sndnv.owe.api.core.Fixed
import io.github.sndnv.owe.api.core.SpaceId
import io.github.sndnv.owe.api.core.Tick
import io.github.sndnv.owe.api.entity.EntityId
import io.github.sndnv.owe.api.entity.EntityType
import io.github.sndnv.owe.api.entity.column.Column
import io.github.sndnv.owe.simulation.SimulationState

import java.util.Arrays

final class EntityStore private (registry: EntityTypeRegistry, allocator: EntityAllocator, initialCapacity: Int) {
  private val storages = registry.types.map(TypeStorage(_, initialCapacity)).toArray
  private var typeIndices: Array[Int] = new Array[Int](Math.max(initialCapacity, allocator.indexLimit))
  private var slots: Array[Int] = new Array[Int](typeIndices.length)
  private var spaces: Array[Int] = new Array[Int](typeIndices.length)

  def spawn(entityType: EntityType, space: SpaceId): EntityId = {
    val typeIndex = registry.indexOf(entityType)
    val id = allocator.allocate()
    place(id, typeIndex, space)
    id
  }

  def despawn(id: EntityId): Unit = {
    requireAlive(id)
    storages(typeIndices(id.index)).release(slots(id.index))
    allocator.release(id)
  }

  def isAlive(id: EntityId): Boolean = allocator.isAlive(id)

  def typeOf(id: EntityId): EntityType = {
    requireAlive(id)
    registry.types(typeIndices(id.index))
  }

  def spaceOf(id: EntityId): SpaceId = {
    requireAlive(id)
    SpaceId(spaces(id.index))
  }

  def count(entityType: EntityType, space: SpaceId): Int = {
    var found = 0
    foreach(entityType, space)(_ => found += 1)
    found
  }

  def foreach(entityType: EntityType, space: SpaceId)(visit: EntityId => Unit): Unit = {
    val typeIndex = registry.indexOf(entityType)
    (0 until allocator.indexLimit).foreach { index =>
      val id = allocator.liveId(index)
      if (!id.isEmpty && typeIndices(index) == typeIndex && spaces(index) == space.value) visit(id)
    }
  }

  private[simulation] def typeIndexOf(id: EntityId): Int = {
    requireAlive(id)
    typeIndices(id.index)
  }

  private[simulation] def alive: Vector[EntityId] =
    (0 until allocator.indexLimit).map(allocator.liveId).filterNot(_.isEmpty).toVector

  private[simulation] def allocatorState: SimulationState.Allocator = allocator.state

  def get(column: Column.OfInt, id: EntityId): Int =
    storage(column, id).ints(column.position)(slots(id.index))

  def set(column: Column.OfInt, id: EntityId, value: Int): Unit =
    storage(column, id).ints(column.position)(slots(id.index)) = value

  def get(column: Column.OfFixed, id: EntityId): Fixed =
    Fixed.fromRaw(storage(column, id).ints(column.position)(slots(id.index)))

  def set(column: Column.OfFixed, id: EntityId, value: Fixed): Unit =
    storage(column, id).ints(column.position)(slots(id.index)) = value.raw

  def get(column: Column.OfLong, id: EntityId): Long =
    storage(column, id).longs(column.position)(slots(id.index))

  def set(column: Column.OfLong, id: EntityId, value: Long): Unit =
    storage(column, id).longs(column.position)(slots(id.index)) = value

  def get(column: Column.OfTick, id: EntityId): Tick =
    Tick(storage(column, id).longs(column.position)(slots(id.index)))

  def set(column: Column.OfTick, id: EntityId, value: Tick): Unit =
    storage(column, id).longs(column.position)(slots(id.index)) = value.value

  def get(column: Column.OfEntityId, id: EntityId): EntityId =
    EntityId.fromValue(storage(column, id).longs(column.position)(slots(id.index)))

  def set(column: Column.OfEntityId, id: EntityId, value: EntityId): Unit =
    storage(column, id).longs(column.position)(slots(id.index)) = value.value

  def get(column: Column.OfBoolean, id: EntityId): Boolean =
    storage(column, id).booleans(column.position)(slots(id.index))

  def set(column: Column.OfBoolean, id: EntityId, value: Boolean): Unit =
    storage(column, id).booleans(column.position)(slots(id.index)) = value

  private def storage(column: Column, id: EntityId): TypeStorage = {
    requireAlive(id)
    val storage = storages(typeIndices(id.index))
    require(
      storage.entityType.typeKey eq column.owner,
      s"Column [${column.owner.name}.${column.name}] does not belong to entity [${id.value}] of type [${storage.entityType.name}]"
    )
    storage
  }

  private def requireAlive(id: EntityId): Unit =
    require(allocator.isAlive(id), s"Entity [${id.value}] is not alive")

  private def place(id: EntityId, typeIndex: Int, space: SpaceId): Unit = {
    if (id.index >= typeIndices.length) grow()
    typeIndices(id.index) = typeIndex
    slots(id.index) = storages(typeIndex).acquire()
    spaces(id.index) = space.value
  }

  private def grow(): Unit = {
    val capacity = Math.multiplyExact(typeIndices.length, 2)
    typeIndices = Arrays.copyOf(typeIndices, capacity)
    slots = Arrays.copyOf(slots, capacity)
    spaces = Arrays.copyOf(spaces, capacity)
  }
}

object EntityStore {
  def apply(registry: EntityTypeRegistry, initialCapacity: Int): EntityStore =
    new EntityStore(registry, EntityAllocator(initialCapacity), initialCapacity)

  private[simulation] def restore(
    registry: EntityTypeRegistry,
    allocator: SimulationState.Allocator,
    entities: Seq[(EntityId, Int, SpaceId)],
    initialCapacity: Int
  ): EntityStore = {
    val store =
      new EntityStore(registry, EntityAllocator.restore(allocator, entities.map(_._1), initialCapacity), initialCapacity)
    entities.foreach((id, typeIndex, space) => store.place(id, typeIndex, space))
    store
  }
}
