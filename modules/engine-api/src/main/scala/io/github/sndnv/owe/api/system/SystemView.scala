package io.github.sndnv.owe.api.system

import io.github.sndnv.owe.api.core.Fixed
import io.github.sndnv.owe.api.core.SpaceId
import io.github.sndnv.owe.api.core.Tick
import io.github.sndnv.owe.api.entity.EntityId
import io.github.sndnv.owe.api.entity.EntityType
import io.github.sndnv.owe.api.entity.SpawnContext
import io.github.sndnv.owe.api.entity.WakeRequest
import io.github.sndnv.owe.api.entity.column.Column
import io.github.sndnv.owe.api.event.Event
import io.github.sndnv.owe.api.log.SimulationLog
import io.github.sndnv.owe.api.random.RandomPurpose
import io.github.sndnv.owe.api.random.RandomStream

trait SystemView {
  def tick: Tick
  def space: SpaceId

  def get(column: Column.OfInt, entity: EntityId): Int
  def get(column: Column.OfFixed, entity: EntityId): Fixed
  def get(column: Column.OfLong, entity: EntityId): Long
  def get(column: Column.OfTick, entity: EntityId): Tick
  def get(column: Column.OfEntityId, entity: EntityId): EntityId
  def get(column: Column.OfBoolean, entity: EntityId): Boolean

  def isAlive(entity: EntityId): Boolean

  def typeOf(entity: EntityId): EntityType

  def count(entityType: EntityType): Int

  def foreach(entityType: EntityType)(visit: EntityId => Unit): Unit

  def log: SimulationLog
}

object SystemView {
  trait Compute extends SystemView {
    def random(purpose: RandomPurpose): RandomStream
  }

  trait Setup extends SystemView {
    def set(column: Column.OfInt, entity: EntityId, value: Int): Unit
    def set(column: Column.OfFixed, entity: EntityId, value: Fixed): Unit
    def set(column: Column.OfLong, entity: EntityId, value: Long): Unit
    def set(column: Column.OfTick, entity: EntityId, value: Tick): Unit
    def set(column: Column.OfEntityId, entity: EntityId, value: EntityId): Unit
    def set(column: Column.OfBoolean, entity: EntityId, value: Boolean): Unit

    def spawn(entityType: EntityType, wake: WakeRequest)(initializer: SpawnContext => Unit): EntityId
  }

  trait Commit extends Setup {
    def despawn(entity: EntityId): Unit

    def wake(entity: EntityId): Unit

    def emit(event: Event): Unit
  }
}
