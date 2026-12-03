package io.github.sndnv.owe.api.entity

import io.github.sndnv.owe.api.core.Fixed
import io.github.sndnv.owe.api.core.SpaceId
import io.github.sndnv.owe.api.core.Tick
import io.github.sndnv.owe.api.entity.column.Column
import io.github.sndnv.owe.api.event.Event
import io.github.sndnv.owe.api.log.SimulationLog
import io.github.sndnv.owe.api.random.RandomPurpose
import io.github.sndnv.owe.api.random.RandomStream

trait EntityContext {
  def self: EntityId
  def tick: Tick
  def space: SpaceId

  def get(column: Column.OfInt): Int
  def get(column: Column.OfFixed): Fixed
  def get(column: Column.OfLong): Long
  def get(column: Column.OfTick): Tick
  def get(column: Column.OfEntityId): EntityId
  def get(column: Column.OfBoolean): Boolean

  def set(column: Column.OfInt, value: Int): Unit
  def set(column: Column.OfFixed, value: Fixed): Unit
  def set(column: Column.OfLong, value: Long): Unit
  def set(column: Column.OfTick, value: Tick): Unit
  def set(column: Column.OfEntityId, value: EntityId): Unit
  def set(column: Column.OfBoolean, value: Boolean): Unit

  def random(purpose: RandomPurpose): RandomStream

  def despawn(): Unit

  def emit(event: Event): Unit

  def log: SimulationLog
}

object EntityContext {
  trait Receive extends EntityContext

  trait Update extends EntityContext {
    def get(column: Column.OfInt, entity: EntityId): Int
    def get(column: Column.OfFixed, entity: EntityId): Fixed
    def get(column: Column.OfLong, entity: EntityId): Long
    def get(column: Column.OfTick, entity: EntityId): Tick
    def get(column: Column.OfEntityId, entity: EntityId): EntityId
    def get(column: Column.OfBoolean, entity: EntityId): Boolean

    def isAlive(entity: EntityId): Boolean

    def send(target: EntityId, message: Message): Unit

    def spawn(entityType: EntityType, wake: WakeRequest)(initializer: SpawnContext => Unit): Unit
  }
}
