package io.github.sndnv.owe.api.system

import io.github.sndnv.owe.api.core.FactionId
import io.github.sndnv.owe.api.core.Fixed
import io.github.sndnv.owe.api.core.SpaceId
import io.github.sndnv.owe.api.core.Tick
import io.github.sndnv.owe.api.effect.AreaEffect
import io.github.sndnv.owe.api.entity.EntityId
import io.github.sndnv.owe.api.entity.EntityType
import io.github.sndnv.owe.api.entity.SpawnContext
import io.github.sndnv.owe.api.entity.WakeRequest
import io.github.sndnv.owe.api.entity.column.Column
import io.github.sndnv.owe.api.event.Event
import io.github.sndnv.owe.api.log.SimulationLog
import io.github.sndnv.owe.api.map.MapSize
import io.github.sndnv.owe.api.map.TileCoordinate
import io.github.sndnv.owe.api.map.TileLayer
import io.github.sndnv.owe.api.map.TileRectangle
import io.github.sndnv.owe.api.movement.Hub
import io.github.sndnv.owe.api.movement.Location
import io.github.sndnv.owe.api.movement.MovementStatus
import io.github.sndnv.owe.api.movement.NetworkId
import io.github.sndnv.owe.api.movement.Position
import io.github.sndnv.owe.api.movement.Segment
import io.github.sndnv.owe.api.placement.Placed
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

  def mapSize: Option[MapSize]

  def height(tile: TileCoordinate): Int

  def get(layer: TileLayer.OfInt, tile: TileCoordinate): Int
  def get(layer: TileLayer.OfFixed, tile: TileCoordinate): Fixed
  def get(layer: TileLayer.OfLong, tile: TileCoordinate): Long
  def get(layer: TileLayer.OfTick, tile: TileCoordinate): Tick
  def get(layer: TileLayer.OfEntityId, tile: TileCoordinate): EntityId
  def get(layer: TileLayer.OfBoolean, tile: TileCoordinate): Boolean

  def occupant(tile: TileCoordinate): EntityId

  def placementOf(entity: EntityId): Placed

  def childrenOf(parent: EntityId): Vector[EntityId]

  def foreach(entityType: EntityType, area: TileRectangle)(visit: EntityId => Unit): Unit

  def foreach(entityType: EntityType, area: TileRectangle, network: NetworkId)(visit: EntityId => Unit): Unit

  def attachmentsOf(entity: EntityId): Vector[TileCoordinate]

  def networkOf(entity: EntityId): NetworkId

  def locationOf(entity: EntityId): Location

  def statusOf(entity: EntityId): MovementStatus

  def targetOf(entity: EntityId): EntityId

  def positionOf(entity: EntityId): Position

  def segmentOf(entity: EntityId): Option[Segment]

  def factionCount(chunk: Int, faction: FactionId): Int

  def effect(effect: AreaEffect, tile: TileCoordinate): Int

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

    def setHeight(tile: TileCoordinate, value: Int): Unit

    def set(layer: TileLayer.OfInt, tile: TileCoordinate, value: Int): Unit
    def set(layer: TileLayer.OfFixed, tile: TileCoordinate, value: Fixed): Unit
    def set(layer: TileLayer.OfLong, tile: TileCoordinate, value: Long): Unit
    def set(layer: TileLayer.OfTick, tile: TileCoordinate, value: Tick): Unit
    def set(layer: TileLayer.OfEntityId, tile: TileCoordinate, value: EntityId): Unit
    def set(layer: TileLayer.OfBoolean, tile: TileCoordinate, value: Boolean): Unit

    def spawn(entityType: EntityType, wake: WakeRequest)(initializer: SpawnContext => Unit): EntityId
  }

  trait Commit extends Setup {
    def despawn(entity: EntityId): Unit

    def wake(entity: EntityId): Unit

    def emit(event: Event): Unit

    def declareHub(hub: Hub): Unit

    def removeHub(hub: Hub): Unit
  }
}
